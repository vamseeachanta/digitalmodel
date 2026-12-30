# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the subsea/hipps module report from committed code and synthetic inputs.

Both --scratch (outside the checkout) and --output-dir must be explicit.
Only public package functions are executed; no licensed solver is run.
Every figure is an inline SVG drawn here from the computed results.
"""
import argparse
import ast
import hashlib
import html
import json
import math
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/subsea/hipps"
REVIEWED_REVISION = "3bf22882c8eca0153300680b09f1d3da557e6412"
PACK = f"{PACKAGE}/docs/agent-pack.md"
REVIEWED_MODULES = ["sil_analysis", "overpressure", "pressure_surge", "valve_sizing"]
PACK_TEST = "tests/subsea/hipps/test_agent_pack_examples.py"
FIX_TEST = "tests/subsea/hipps/test_review_fixes_3340.py"
SURGE_TEST = "tests/subsea/hipps/test_flow_hydraulics.py"
REPORT_TEST = "tests/reporting/test_hipps_module_report.py"
STYLE = ["docs/api/_assets/brand.css", "docs/api/cfd/turbulent-flat-plate-verification.html"]
LIMITS = "src/digitalmodel/common/limits.py"
SOURCES = [f"{PACKAGE}/{name}.py" for name in ["__init__", *REVIEWED_MODULES]] + [
    LIMITS, PACK, PACK_TEST, FIX_TEST, SURGE_TEST, REPORT_TEST, *STYLE,
]
CHANGES = [{"revision": "A", "date": "2026-12-21", "change":
            "Initial module report for #3340: public API inventory, synthetic SIL, closure-envelope, "
            "surge and valve-sizing values against hand calculations, review findings F1 and F2 "
            "corrected, F3 to F6 open."},
            {"revision": "B", "date": "2026-12-26", "change":
             "Pin the reviewed package on main. The manifest binds the updated shared limit checks by digest. Worked values are unchanged."},
            {"revision": "C", "date": "2026-12-26", "change":
             "Adds SIL crossings and the wave round trip to the curves, evaluates valve closure and includes equality at choking."}]

# All inputs are synthetic illustrations chosen for this report. They are not
# vendor failure rates, a project design pressure or a qualified fluid basis.
INPUTS = {
    "sil": {"lambda_du_per_h": 2e-6, "proof_test_interval_h": 8760.0, "beta": 0.05,
            "target_sil": 3,
            "sweep_intervals_h": [730.0, 2190.0, 4380.0, 8760.0, 17520.0, 26280.0, 43800.0]},
    "envelope": {"p_initial_mpa": 10.0, "p_design_mpa": 15.0, "dpdt_mpa_s": 1.0,
                 "t_detect_s": 0.5, "t_logic_s": 0.5, "stroke_length_m": 0.3,
                 "actuator_speed_m_s": 0.1,
                 "sweep_stroke_s": [0.0, 1.0, 2.0, 3.0, 4.0, 5.0, 6.0]},
    "surge": {"length_m": 5000.0, "diameter_m": 0.3, "wall_thickness_m": 0.0127,
              "density_kg_m3": 850.0, "bulk_modulus_pa": 1.5e9, "elastic_modulus_pa": 207e9,
              "restraint_factor": 1.0, "initial_flow_m3_s": 0.1,
              "reservoir_pressure_pa": 10e6, "downstream_pressure_pa": 9.5e6,
              "closure_time_s": 2.0, "cells": 20,
              "sweep_closure_s": [0.0, 1.0, 2.0, 4.0, 6.0, 8.0, 12.0, 16.0, 24.0, 32.0]},
    "liquid": {"coefficient": 2.0, "p_upstream": 100.0, "p_downstream": 0.0,
               "specific_gravity": 1.0, "unit_constant": 1.0, "piping_factor": 1.0,
               "recovery_factor": 0.5, "critical_pressure_ratio": 1.0, "vapor_pressure": 0.0},
    "gas": {"coefficient": 2.0, "p_upstream": 100.0, "p_downstream": 50.0, "density": 1.0,
            "unit_constant": 1.0, "piping_factor": 1.0, "choked_ratio": 0.7},
}


def json_text(value):
    """Canonical evidence encoding; no paths, clocks or non-finite numbers."""
    return json.dumps(value, sort_keys=True, indent=2, ensure_ascii=False, allow_nan=False) + "\n"


def _surge_duration(closure_s, acoustic_speed, length):
    """Closure plus three wave round trips, so the first peak and two reflections show."""
    return closure_s + 3 * 2 * length / acoustic_speed


def calculate(scratch):
    """Run the public HIPPS functions on the synthetic basis."""
    scratch = Path(scratch).resolve()
    if scratch == ROOT or ROOT in scratch.parents:
        raise ValueError("Calculation scratch must be outside the checkout")
    scratch.mkdir(parents=True, exist_ok=True)
    from digitalmodel.subsea.hipps import (
        classify_sil, closure_fraction, gas_mass_capacity, joukowsky_rise, liquid_capacity,
        overpressure_envelope, pfd_avg_1oo1, pfd_avg_1oo2, required_liquid_coefficient,
        simulate_surge, stroke_time, wave_speed,
    )

    s, e, w = INPUTS["sil"], INPUTS["envelope"], INPUTS["surge"]
    lam, ti, beta = s["lambda_du_per_h"], s["proof_test_interval_h"], s["beta"]
    results = {}
    for name, pfd in (("1oo1", pfd_avg_1oo1(lam, ti)), ("1oo2", pfd_avg_1oo2(lam, ti, beta))):
        c = classify_sil(pfd, target_sil=s["target_sil"])
        results[name] = {"pfd_avg": pfd, "sil": int(c.sil), "rrf": c.rrf,
                         "meets_target": c.meets_target}

    def pfd_row(t):
        return {"proof_test_interval_h": t, "pfd_1oo1": pfd_avg_1oo1(lam, t),
                "pfd_1oo2": pfd_avg_1oo2(lam, t, beta)}

    intervals = s["sweep_intervals_h"]
    results["sweep"] = [pfd_row(t) for t in intervals]
    # Keep adjacent log-plot points close and include both sets of band edges.
    times = set(intervals)
    t = min(intervals)
    while t < max(intervals):
        times.add(t)
        t *= 1.05
    a, b = ((1 - beta) * lam)**2 / 3, beta * lam / 2
    for edge in (1e-4, 1e-3, 1e-2):
        times.update((2 * edge / lam, 2 * edge / (b + math.sqrt(b * b + 4 * a * edge))))
    results["curve"] = [pfd_row(t) for t in sorted(times) if min(intervals) <= t <= max(intervals)]

    stroke = stroke_time(stroke_length=e["stroke_length_m"], actuator_speed=e["actuator_speed_m_s"])

    def envelope(t_close):
        r = overpressure_envelope(e["p_initial_mpa"], e["p_design_mpa"], e["dpdt_mpa_s"],
                                  t_close, t_detect=e["t_detect_s"], t_logic=e["t_logic_s"])
        return {"t_close_s": t_close, "t_response_s": r.t_response, "p_at_close_mpa": r.p_at_close,
                "margin_mpa": r.margin, "utilisation": r.utilisation, "passed": r.passed}

    env = {"stroke_time_s": stroke, "case": envelope(stroke),
           "sweep": [envelope(t) for t in e["sweep_stroke_s"]]}

    speed = wave_speed(density=w["density_kg_m3"], bulk_modulus=w["bulk_modulus_pa"],
                       diameter=w["diameter_m"], wall_thickness=w["wall_thickness_m"],
                       elastic_modulus=w["elastic_modulus_pa"],
                       restraint_factor=w["restraint_factor"])
    area = math.pi * w["diameter_m"] ** 2 / 4
    velocity = w["initial_flow_m3_s"] / area
    rise = joukowsky_rise(w["density_kg_m3"], speed, velocity)

    def surge(closure):
        return simulate_surge(
            length=w["length_m"], diameter=w["diameter_m"], density=w["density_kg_m3"],
            acoustic_speed=speed, initial_flow=w["initial_flow_m3_s"],
            reservoir_pressure=w["reservoir_pressure_pa"],
            downstream_pressure=w["downstream_pressure_pa"], closure_time=closure,
            duration=_surge_duration(closure, speed, w["length_m"]), cells=w["cells"])

    case = surge(w["closure_time_s"])
    sweep = []
    for closure in w["sweep_closure_s"]:
        r = surge(closure)
        sweep.append({"closure_time_s": closure, "peak_pressure_pa": r.peak_pressure_pa,
                      "peak_rise_pa": r.peak_pressure_pa - w["reservoir_pressure_pa"],
                      "sampled_dpdt_pa_s": r.dpdt_pa_s, "time_step_s": r.time_step_s})
    trip = 2 * w["length_m"] / speed
    closures = {trip, *w["sweep_closure_s"]}
    closures.update(i / 4 for i in range(int(max(closures) * 4) + 1))
    surge_data = {
        "curve": [{"closure_time_s": t,
                   "peak_rise_pa": surge(t).peak_pressure_pa - w["reservoir_pressure_pa"]}
                  for t in sorted(closures)],
        "acoustic_speed_m_s": speed, "round_trip_s": 2 * w["length_m"] / speed,
        "velocity_m_s": velocity, "joukowsky_rise_pa": rise,
        "case": {"peak_pressure_pa": case.peak_pressure_pa, "sampled_dpdt_pa_s": case.dpdt_pa_s,
                 "time_step_s": case.time_step_s, "final_valve_flow_m3_s": case.valve_flow_m3_s[-1],
                 "time_s": list(case.time_s), "valve_pressure_pa": list(case.valve_pressure_pa)},
        "sweep": sweep,
    }

    q, g = INPUTS["liquid"], INPUTS["gas"]
    liquid = liquid_capacity(**q)
    hydraulic = {k: v for k, v in q.items() if k != "coefficient"}
    gas = gas_mass_capacity(**g)
    valve = {
        "liquid_rate": liquid.rate, "liquid_effective_drop": liquid.effective_drop,
        "liquid_choked": liquid.choked,
        "required_coefficient": required_liquid_coefficient(rate=liquid.rate, **hydraulic),
        "gas_mass_rate": gas.rate, "gas_effective_drop": gas.effective_drop, "gas_choked": gas.choked,
        "linear_fraction_half_stroke": closure_fraction(1.0, 2.0, "linear"),
        "equal_percentage_fraction_half_stroke": closure_fraction(
            1.0, 2.0, "equal_percentage", rangeability=100.0),
    }
    data = {"inputs": INPUTS, "sil": results, "envelope": env, "surge": surge_data, "valve": valve}
    (scratch / "calculation.json").write_text(json_text(data), encoding="utf-8", newline="\n")
    return data


def canonical_results(data):
    """Encode computed floats to 13 significant digits; keep flags, counts and inputs."""
    def walk(value):
        if isinstance(value, bool) or isinstance(value, (int, str)) or value is None:
            return value
        if isinstance(value, float):
            if not math.isfinite(value):
                raise ValueError("Computed results must be finite")
            return float(f"{value:.13g}")
        if isinstance(value, dict):
            return {key: walk(item) for key, item in value.items()}
        if isinstance(value, (list, tuple)):
            return [walk(item) for item in value]
        raise TypeError(f"unexpected result type {type(value).__name__}")

    return {"inputs": data["inputs"], **{k: walk(data[k]) for k in ("sil", "envelope", "surge", "valve")}}


def source_link(path, label=None):
    """Link a repository file from the delivered report folder."""
    return f'<a href="../../../../{html.escape(path, quote=True)}">{html.escape(label or path)}</a>'


def inventory():
    """Read public functions and classes from source without executing them."""
    units = {
        "sil_analysis": "λ_DU 1/h, proof-test interval h, β dimensionless → PFDavg, RRF dimensionless; SIL band",
        "overpressure": "pressures and pressure/time in one caller unit set, times s → response time, closure pressure, margin, utilisation, verdict",
        "pressure_surge": "SI: Pa absolute, m, kg/m³, m³/s, s → wave speed m/s, rise Pa, valve history, peak Pa, sampled dp/dt Pa/s",
        "valve_sizing": "units set by caller N1/N6 constants; absolute pressures → liquid volume rate or gas mass rate, effective drop, choking flag; stroke s; conductance fraction",
    }
    rows = []
    for name in REVIEWED_MODULES:
        path = f"{PACKAGE}/{name}.py"
        tree = ast.parse((ROOT / path).read_text(encoding="utf-8"))
        callables = []
        for node in tree.body:
            if isinstance(node, ast.FunctionDef) and not node.name.startswith("_"):
                args = ", ".join(arg.arg for arg in [*node.args.args, *node.args.kwonlyargs])
                callables.append(f"{node.name}({args}) [line {node.lineno}]")
            elif isinstance(node, ast.ClassDef) and not node.name.startswith("_"):
                callables.append(f"{node.name} [line {node.lineno}]")
        entries = "<br>".join(html.escape(item) for item in callables)
        rows.append(f'<tr><td>{source_link(path, name)}</td><td><code>{entries}</code></td>'
                    f'<td>{html.escape(units[name])}</td></tr>')
    return "".join(rows)


def _rows(values):
    """Table rows of (label, value, unit, basis, format)."""
    return "".join(f'<tr><td>{html.escape(label)}</td><td>{format(value, fmt)}</td>'
                   f'<td>{html.escape(unit)}</td><td>{basis}</td></tr>'
                   for label, value, unit, basis, fmt in values)


# ---------------------------------------------------------------- figures
COLORS = ["#1f5f8b", "#c4612b", "#5c7d2e", "#7a4f9a"]


def _ticks(lo, hi, count=5):
    """Evenly spaced linear ticks with a round step."""
    raw = (hi - lo) / count
    mag = 10 ** math.floor(math.log10(raw))
    step = min((m * mag for m in (1, 2, 2.5, 5, 10) if m * mag >= raw), default=10 * mag)
    first = math.ceil(lo / step) * step
    return [first + i * step for i in range(int((hi - first) / step + 1e-9) + 1)]


def svg_chart(fig_id, title, xlabel, ylabel, series, *, xlim, ylim, log_y=False, hlines=(), vlines=()):
    """Return an inline SVG line chart. series: (label, xs, ys, dashed, markers)."""
    width, height, left, right, top, bottom = 640, 340, 78, 20, 20, 70
    pw, ph = width - left - right, height - top - bottom
    ty = (lambda v: math.log10(v)) if log_y else (lambda v: v)
    y0, y1 = ty(ylim[0]), ty(ylim[1])

    def px(x):
        return left + (x - xlim[0]) / (xlim[1] - xlim[0]) * pw

    def py(y):
        return top + ph - (ty(y) - y0) / (y1 - y0) * ph

    out = [f'<svg id="{fig_id}" role="img" aria-labelledby="{fig_id}-t" viewBox="0 0 {width} {height}" '
           f'width="100%" style="max-width:{width}px;background:#fff">',
           f'<title id="{fig_id}-t">{html.escape(title)}</title>',
           f'<rect x="{left}" y="{top}" width="{pw}" height="{ph}" fill="none" stroke="#555"/>']
    for x in _ticks(*xlim):
        out.append(f'<line x1="{px(x):.2f}" y1="{top + ph}" x2="{px(x):.2f}" y2="{top + ph + 5}" stroke="#555"/>'
                   f'<text x="{px(x):.2f}" y="{top + ph + 18}" font-size="11" text-anchor="middle">{x:g}</text>')
    yt = [10.0 ** k for k in range(math.ceil(y0), math.floor(y1) + 1)] if log_y else _ticks(*ylim)
    for y in yt:
        label = f"1e{int(round(math.log10(y)))}" if log_y else f"{y:g}"
        out.append(f'<line x1="{left - 5}" y1="{py(y):.2f}" x2="{left + pw}" y2="{py(y):.2f}" stroke="#ddd"/>'
                   f'<text x="{left - 8}" y="{py(y) + 4:.2f}" font-size="11" text-anchor="end">{label}</text>')
    for value, label in hlines:
        out.append(f'<line x1="{left}" y1="{py(value):.2f}" x2="{left + pw}" y2="{py(value):.2f}" '
                   f'stroke="#999" stroke-dasharray="2 3"/><text x="{left + pw - 4}" y="{py(value) - 4:.2f}" '
                   f'font-size="10" text-anchor="end" fill="#444">{html.escape(label)}</text>')
    for value, label in vlines:
        out.append(f'<line x1="{px(value):.2f}" y1="{top}" x2="{px(value):.2f}" y2="{top + ph}" '
                   f'stroke="#999" stroke-dasharray="2 3"/><text x="{px(value) + 4:.2f}" y="{top + 12}" '
                   f'font-size="10" fill="#444">{html.escape(label)}</text>')
    for i, (label, xs, ys, dashed, markers) in enumerate(series):
        color = COLORS[i % len(COLORS)]
        points = " ".join(f"{px(x):.2f},{py(y):.2f}" for x, y in zip(xs, ys))
        dash = ' stroke-dasharray="6 4"' if dashed else ""
        out.append(f'<polyline points="{points}" fill="none" stroke="{color}" stroke-width="2"{dash}/>')
        if markers:
            out.extend(f'<circle cx="{px(x):.2f}" cy="{py(y):.2f}" r="3" fill="{color}"/>'
                       for x, y in zip(xs, ys))
        out.append(f'<line x1="{left + 10 + 190 * i}" y1="{height - 14}" x2="{left + 34 + 190 * i}" '
                   f'y2="{height - 14}" stroke="{color}" stroke-width="2"{dash}/>'
                   f'<text x="{left + 40 + 190 * i}" y="{height - 10}" font-size="11">{html.escape(label)}</text>')
    out.append(f'<text x="{left + pw / 2}" y="{top + ph + 36}" font-size="12" text-anchor="middle">'
               f'{html.escape(xlabel)}</text>')
    out.append(f'<text transform="translate(16 {top + ph / 2}) rotate(-90)" font-size="12" '
               f'text-anchor="middle">{html.escape(ylabel)}</text></svg>')
    return "".join(out)


def figures(data):
    """Four figures drawn from the canonical results only."""
    sw = data["sil"]["curve"]
    years = [row["proof_test_interval_h"] / 8760 for row in sw]
    fig1 = svg_chart("fig1", "PFDavg against proof-test interval", "Proof-test interval (years)",
                     "PFDavg (dimensionless)",
                     [("1oo1", years, [r["pfd_1oo1"] for r in sw], False, False),
                      ("1oo2, β = 0.05", years, [r["pfd_1oo2"] for r in sw], True, False)],
                     xlim=(0, 5), ylim=(1e-5, 1e-1), log_y=True,
                     hlines=[(1e-2, "SIL 1 / SIL 2"), (1e-3, "SIL 2 / SIL 3"), (1e-4, "SIL 3 / SIL 4")])
    es = data["envelope"]["sweep"]
    p_design = data["inputs"]["envelope"]["p_design_mpa"]
    fig2 = svg_chart("fig2", "Closure pressure against valve stroke time", "Valve stroke time (s)",
                     "Pressure at full closure (MPa)",
                     [("p_initial + dp/dt × (detect + logic + stroke)", [r["t_close_s"] for r in es],
                       [r["p_at_close_mpa"] for r in es], False, True)],
                     xlim=(0, 6), ylim=(10, 18), hlines=[(p_design, "design pressure 15 MPa")])
    s = data["surge"]
    p0 = data["inputs"]["surge"]["reservoir_pressure_pa"]
    case = s["case"]
    fig3 = svg_chart("fig3", "Valve pressure history, 2 s linear closure", "Time (s)",
                     "Valve pressure (MPa, absolute)",
                     [("valve pressure", case["time_s"], [p / 1e6 for p in case["valve_pressure_pa"]],
                       False, False)],
                     xlim=(0, 30), ylim=(8, 12),
                     hlines=[((p0 + s["joukowsky_rise_pa"]) / 1e6, "p0 + ρ a v0"),
                             ((p0 - s["joukowsky_rise_pa"]) / 1e6, "p0 − ρ a v0")],
                     vlines=[(s["round_trip_s"], "2L/a")])
    sweep = s["curve"]
    fig4 = svg_chart("fig4", "Peak pressure rise against closure time", "Valve closure time (s)",
                     "Peak pressure rise (MPa)",
                     [("characteristics solver", [r["closure_time_s"] for r in sweep],
                       [r["peak_rise_pa"] / 1e6 for r in sweep], False, False)],
                     xlim=(0, 32), ylim=(0, 2),
                     hlines=[(s["joukowsky_rise_pa"] / 1e6, "Joukowsky ρ a v0")],
                     vlines=[(s["round_trip_s"], "2L/a")])
    return fig1, fig2, fig3, fig4


def render(data):
    """Render every result cell and figure from the canonical results."""
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / STYLE[0]).read_text(encoding="utf-8"), flags=re.S)
    exemplar = (ROOT / STYLE[1]).read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = "\n".join(line.rstrip() for line in brand.splitlines())
    layout = "\n".join(line.rstrip() for line in layout.splitlines())
    history = "".join("<tr>" + "".join(f"<td>{html.escape(row[key])}</td>"
                      for key in ("revision", "date", "change")) + "</tr>" for row in CHANGES)
    i, sil, env, s, v = data["inputs"], data["sil"], data["envelope"], data["surge"], data["valve"]
    si, ei, wi = i["sil"], i["envelope"], i["surge"]
    one, two, case = sil["1oo1"], sil["1oo2"], env["case"]
    fig1, fig2, fig3, fig4 = figures(data)
    verdict = {True: "meets", False: "does not meet"}
    sil_rows = _rows([
        ("1oo1 PFDavg", one["pfd_avg"], "dimensionless", "[S, H1]", ".6g"),
        ("1oo1 RRF", one["rrf"], "dimensionless", "[S, H1]", ".3f"),
        ("1oo1 SIL band", one["sil"], "level", "[S, H1]", "d"),
        ("1oo2 PFDavg", two["pfd_avg"], "dimensionless", "[S, H2]", ".6g"),
        ("1oo2 RRF", two["rrf"], "dimensionless", "[S, H2]", ".3f"),
        ("1oo2 SIL band", two["sil"], "level", "[S, H2]", "d"),
    ])
    env_rows = _rows([
        ("Valve stroke time", env["stroke_time_s"], "s", "[V, H3]", ".3f"),
        ("Response time", case["t_response_s"], "s", "[P, H3]", ".3f"),
        ("Pressure at full closure", case["p_at_close_mpa"], "MPa", "[P, H3]", ".3f"),
        ("Margin to design pressure", case["margin_mpa"], "MPa", "[P, H3]", ".3f"),
        ("Utilisation", case["utilisation"], "dimensionless", "[P, H3]", ".3f"),
    ])
    sc = s["case"]
    surge_rows = _rows([
        ("Acoustic wave speed a", s["acoustic_speed_m_s"], "m/s", "[W, H4]", ".3f"),
        ("Wave round trip 2L/a", s["round_trip_s"], "s", "[W, H4]", ".3f"),
        ("Initial velocity v0", s["velocity_m_s"], "m/s", "[W, H4]", ".3f"),
        ("Joukowsky rise ρ a v0", s["joukowsky_rise_pa"] / 1e6, "MPa", "[W, H4]", ".3f"),
        ("Peak pressure, 2 s closure", sc["peak_pressure_pa"] / 1e6, "MPa absolute", "[W, H4]", ".3f"),
        ("Valve flow at end of run", sc["final_valve_flow_m3_s"], "m³/s", "[W, H4]", ".3f"),
        ("Sampled valve dp/dt, 2 s closure", sc["sampled_dpdt_pa_s"] / 1e6, "MPa/s", "[W]", ".3f"),
        ("Characteristic time step", sc["time_step_s"], "s", "[W]", ".3f"),
    ])
    sweep_rows = "".join(
        f'<tr><td>{r["closure_time_s"]:.3f}</td><td>{r["peak_rise_pa"] / 1e6:.3f}</td>'
        f'<td>{r["peak_rise_pa"] / s["joukowsky_rise_pa"]:.3f}</td>'
        f'<td>{r["sampled_dpdt_pa_s"] / 1e6:.3f}</td></tr>' for r in s["sweep"])
    valve_rows = _rows([
        ("Liquid sizing drop min(Δp, (F_LP/F_p)²(p1 − F_F p_v))", v["liquid_effective_drop"], "caller pressure unit", "[V, H5]", ".3f"),
        ("Liquid rate", v["liquid_rate"], "unit set by N1", "[V, H5]", ".3f"),
        ("Coefficient recovered by inversion", v["required_coefficient"], "unit set by N1", "[V, H5]", ".3f"),
        ("Gas sizing drop x p1", v["gas_effective_drop"], "caller pressure unit", "[V, H5]", ".3f"),
        ("Gas mass rate", v["gas_mass_rate"], "unit set by N6", "[V, H5]", ".6f"),
        ("Linear conductance at half stroke", v["linear_fraction_half_stroke"], "dimensionless", "[V, H5]", ".3f"),
        ("Equal-percentage conductance at half stroke, R = 100", v["equal_percentage_fraction_half_stroke"], "dimensionless", "[V, H5]", ".3f"),
    ])
    references = "".join(f'<li>{source_link(path)}; SHA-256: '
                         f'<code>{hashlib.sha256((ROOT / path).read_bytes()).hexdigest()}</code></li>'
                         for path in SOURCES)
    payload = json_text(data).replace("<", "\\u003c").replace("&", "\\u0026")
    max_stroke = (ei["p_design_mpa"] - ei["p_initial_mpa"]) / ei["dpdt_mpa_s"] - ei["t_detect_s"] - ei["t_logic_s"]
    fast = [r for r in s["sweep"] if r["closure_time_s"] <= s["round_trip_s"]]
    return f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>HIPPS module analysis</title><style>{brand}\n{layout}</style></head>
<body class="hs-doc"><main class="wrap">
<header><h1>HIPPS module analysis</h1><p>PFD and SIL bands, closure envelope, liquid surge and valve sizing</p></header>
<nav aria-label="Evidence"><a href="results.json">Canonical results</a> · <a href="manifest.json">Byte manifest</a> · <a href="README.md">Rebuild instructions</a> · <a href="#changes-panel">Change history</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For the synthetic case (λ_DU = {si["lambda_du_per_h"]:g} per hour per valve, proof test every {si["proof_test_interval_h"]:.0f} h, β = {si["beta"]}), a single HIPPS valve (1oo1) gives PFDavg {one["pfd_avg"]:.6g}, which is in the SIL {one["sil"]} band and {verdict[one["meets_target"]]} the SIL {si["target_sil"]} target. Two valves voted 1oo2 give PFDavg {two["pfd_avg"]:.6g}, SIL {two["sil"]}, which {verdict[two["meets_target"]]} it. With a bounding rise of {ei["dpdt_mpa_s"]:.3f} MPa/s from {ei["p_initial_mpa"]:.3f} MPa, a {env["stroke_time_s"]:.3f} s stroke closes at {case["p_at_close_mpa"]:.3f} MPa against a {ei["p_design_mpa"]:.3f} MPa design pressure (utilisation {case["utilisation"]:.3f}); the longest stroke that stays at design pressure is {max_stroke:.3f} s. For a 5 km liquid line, every closure faster than the wave round trip 2L/a = {s["round_trip_s"]:.3f} s reaches the full Joukowsky rise of {s["joukowsky_rise_pa"] / 1e6:.3f} MPa, so faster valve closure does not reduce the surge peak below that value. The public functions reproduce independent hand values for every number in this report [H1 to H5]. Two input-validation defects were corrected (F1, F2); four findings remain open (F3 to F6). API 17O, IEC 61508 and IEC 61511 qualification is NOT_EVALUATED.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Report revisions; the same rows are in <a href="changes.json">changes.json</a>.</p>
<h2 id="s2">2. Context and scope</h2>
<p>Reviewed source revision: <code>{REVIEWED_REVISION}</code> with the corrections of this report; the manifest binds the exact source bytes. A HIPPS closes fast-acting valves to keep a downstream segment rated below the source pressure from exceeding its design pressure. The package supplies low-demand PFD arithmetic and SIL-band classification [S], a linear closure-pressure screen [P], a frictionless single-reach liquid characteristics solver [W] and caller-factor valve sizing with idealized closure laws [V]. FMEDA roll-up, architectural constraints, multiphase or gas transients, friction, cavitation and standards qualification are outside its scope (knowledge pack [A], section 1).</p>
<table><thead><tr><th>Source</th><th>Public functions and classes (parameter names)</th><th>Input → output and units</th></tr></thead><tbody>{inventory()}</tbody></table>
<p class="caption">Table 2. Public API of <code>subsea/hipps</code>, read from source.</p>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are synthetic and chosen for this report. None is a vendor failure rate, a project design pressure or a qualified fluid property; each would need a project basis before use.</p>
<table><thead><tr><th>Input</th><th>Value and units</th><th>Basis</th></tr></thead><tbody>
<tr><td>Dangerous-undetected failure rate λ_DU per valve, proof-test interval, common-cause β, target</td><td>{si["lambda_du_per_h"]:g} 1/h, {si["proof_test_interval_h"]:.0f} h, {si["beta"]}, SIL {si["target_sil"]}</td><td>Synthetic</td></tr>
<tr><td>Initial pressure, design pressure, bounding rise rate</td><td>{ei["p_initial_mpa"]:.3f} MPa, {ei["p_design_mpa"]:.3f} MPa, {ei["dpdt_mpa_s"]:.3f} MPa/s</td><td>Synthetic</td></tr>
<tr><td>Detection delay, logic delay, stroke length, actuator speed</td><td>{ei["t_detect_s"]:.3f} s, {ei["t_logic_s"]:.3f} s, {ei["stroke_length_m"]:.3f} m, {ei["actuator_speed_m_s"]:.3f} m/s</td><td>Synthetic</td></tr>
<tr><td>Line length, internal diameter, wall thickness</td><td>{wi["length_m"]:.0f} m, {wi["diameter_m"]:.3f} m, {wi["wall_thickness_m"] * 1000:.3f} mm</td><td>Synthetic</td></tr>
<tr><td>Liquid density, bulk modulus; wall modulus; restraint factor</td><td>{wi["density_kg_m3"]:.0f} kg/m³, {wi["bulk_modulus_pa"] / 1e9:.3f} GPa; {wi["elastic_modulus_pa"] / 1e9:.3f} GPa; {wi["restraint_factor"]}</td><td>Synthetic; restraint 1 means no axial-stress correction</td></tr>
<tr><td>Initial flow, reservoir and downstream pressure (absolute), closure time, cells</td><td>{wi["initial_flow_m3_s"]} m³/s, {wi["reservoir_pressure_pa"] / 1e6:.3f} MPa, {wi["downstream_pressure_pa"] / 1e6:.3f} MPa, {wi["closure_time_s"]:.3f} s, {wi["cells"]}</td><td>Synthetic</td></tr>
<tr><td>Liquid and gas valve inputs</td><td>Dimensionless unit set: N1 = N6 = F_p = 1, as in the knowledge-pack example [A, section 4]</td><td>Synthetic; no handbook table value</td></tr>
</tbody></table>
<p class="caption">Table 3. Synthetic input basis.</p>
<details><summary>Machine-readable inputs</summary><pre>{html.escape(json_text(i))}</pre></details>
<h2 id="s4">4. Method</h2>
<p>[S] PFDavg(1oo1) = λ_DU T/2 and PFDavg(1oo2) = ((1 − β) λ_DU)² T²/3 + β λ_DU T/2, attributed in the code to the IEC 61508-6 Annex B simplified equations with repair time neglected; RRF = 1/PFDavg; the SIL band is the decade [10^−(n+1), 10^−n) of the low-demand table the code attributes to IEC 61508-1 Table 2. The clause attributions are UNVERIFIED in the knowledge pack [A, section 3]; the hand checks H1 and H2 derive the same expressions independently as time averages. [P] t_response = t_detect + t_logic + t_close; p_close = p_initial + (dp/dt) t_response; pass when p_close ≤ p_design (equality judged to 1e-9 relative, [L]). [W] 1/(ρa²) = 1/K + c D/(E t) with restraint factor c; Δp = ρ a Δv; characteristic invariants p ± Z q with Z = ρ a/A on a grid with Δt = Δx/a, a fixed-pressure reservoir upstream and a one-way square-root valve law downstream. [V] Liquid q = N1 F_p C √(Δp_sizing/SG) with Δp_sizing = min(Δp, (F_LP/F_p)²(p1 − F_F p_v)); gas w = N6 F_p C Y √(x p1 ρ1), x = min(Δp/p1, x_choked), Y = 1 − x/(3 x_choked), from the Emerson Control Valve Handbook, sixth edition (2023), sections 5.8.2 to 5.9.3, as cited in the module.</p>
<h2 id="s5">5. Worked calculation</h2>
<p>[H1] PFDavg(1oo1) = 2 × 10⁻⁶ × 8760/2 = 0.00876, in [10⁻³, 10⁻²), so SIL 2; RRF = 1/0.00876. Independent derivation: with a constant rate and a perfect proof test every T hours, the unavailability of a channel at time t after a test is approximately λt, and its time average over [0, T] is λT/2.</p>
<p>[H2] For two independent channels the unavailability is (λt)², whose average over [0, T] is λ²T²/3; the common-cause share β fails both channels together and adds βλT/2. With (1 − β)λ = 1.9 × 10⁻⁶: (1.9 × 10⁻⁶)² × 8760²/3 + 0.05 × 2 × 10⁻⁶ × 8760/2 = 9.2341 × 10⁻⁵ + 4.38 × 10⁻⁴ = {two["pfd_avg"]:.6g}, in [10⁻⁴, 10⁻³), so SIL 3. Common cause supplies {100 * (0.05 * 2e-6 * 8760 / 2) / two["pfd_avg"]:.3f} % of it, so β, not redundancy, governs this result.</p>
<p>[H3] Stroke = 0.3/0.1 = 3 s; response = 0.5 + 0.5 + 3 = 4 s; p_close = 10 + 1 × 4 = 14 MPa; margin = 15 − 14 = 1 MPa; utilisation = 14/15. The longest stroke at design pressure is (15 − 10)/1 − 0.5 − 0.5 = 4 s.</p>
<p>[H4] a = [850 (1/(1.5 × 10⁹) + 0.3/(207 × 10⁹ × 0.0127))]^(−1/2) m/s; v0 = 0.1/(π 0.3²/4) m/s; Δp_J = 850 a v0. Along the C+ characteristic arriving at the valve from the undisturbed line, p + Zq keeps its initial value p0 + Z q0. While no reflection from the reservoir has returned (closure time ≤ 2L/a), the valve reaches q = 0 on such a characteristic, so the peak is exactly p0 + Z q0 = p0 + ρ a v0. The reservoir reflection then bounds the pressure between p0 ± ρ a v0 in this frictionless model, and slower closures, which let the relief wave return before closure, give a lower peak. After full closure the valve flow is zero.</p>
<p>[H5] Liquid: limit (0.5/1)² × (100 − 0) = 25; Δp_sizing = min(100, 25) = 25, choked; q = 1 × 1 × 2 × √25 = 10; inversion with unit coefficient gives 10/5 = 2. Gas: x = min(50/100, 0.7) = 0.5, not choked; Y = 1 − 0.5/2.1; w = 2 Y √(0.5 × 100 × 1); sizing drop 0.5 × 100 = 50. Closure laws at t/T = 0.5: linear 1 − 0.5 = 0.5; equal percentage 100^(−0.5) = 0.1.</p>
<h2 id="s6">6. Checks</h2>
<p>The report tests [Q] compare the canonical results and a fresh run of the public functions with H1 to H5. Relative tolerance is 1e-12 for closed forms, which covers floating-point and 13-digit serialization roundoff; the surge peak uses 1e-9 because it is accumulated over the characteristic march. Absolute tolerance is zero except for quantities that are exactly zero. A negative control changes a delivered value, regenerates an internally consistent report and manifest, and requires the hand checks to fail. Two clean builds must give identical bytes, and every manifest digest is read back. Findings F1 and F2 have their own tests [F]; each fails on the reviewed revision.</p>
<h2 id="s7">7. Results</h2>
<p>Every cell and figure is formatted from the canonical results; values carry 13 significant digits in <a href="results.json">results.json</a>.</p>
<table><thead><tr><th>Reliability quantity</th><th>Value</th><th>Unit</th><th>Basis</th></tr></thead><tbody>{sil_rows}</tbody></table>
<p class="caption">Table 4. PFDavg, RRF and SIL band for 1oo1 and 1oo2 (target SIL {si["target_sil"]}: 1oo1 {verdict[one["meets_target"]]}, 1oo2 {verdict[two["meets_target"]]}).</p>
<figure>{fig1}<figcaption>Figure 1. PFDavg against proof-test interval for the synthetic λ_DU; dotted lines are the SIL band boundaries encoded in [S]. 1oo1 leaves the SIL 2 band at 10,000 h (1.14 years); 1oo2 leaves the SIL 3 band between the 1-year and 2-year intervals.</figcaption></figure>
<table><thead><tr><th>Envelope quantity</th><th>Value</th><th>Unit</th><th>Basis</th></tr></thead><tbody>{env_rows}</tbody></table>
<p class="caption">Table 5. Closure envelope for the {env["stroke_time_s"]:.3f} s stroke ({"PASS" if case["passed"] else "FAIL"} against p_close ≤ p_design).</p>
<figure>{fig2}<figcaption>Figure 2. Pressure at full closure against stroke time with 1 s of detection and logic delay; the line crosses the design pressure at {max_stroke:.3f} s.</figcaption></figure>
<table><thead><tr><th>Surge quantity</th><th>Value</th><th>Unit</th><th>Basis</th></tr></thead><tbody>{surge_rows}</tbody></table>
<p class="caption">Table 6. Liquid surge for the synthetic 5 km line and a 2 s linear closure.</p>
<figure>{fig3}<figcaption>Figure 3. Valve pressure history for the 2 s linear closure. The valve reaches p0 + ρ a v0 at closure and the reservoir reflection returns at 2L/a; without friction the oscillation does not decay.</figcaption></figure>
<table><thead><tr><th>Closure time (s)</th><th>Peak rise (MPa)</th><th>Peak / Joukowsky</th><th>Sampled dp/dt (MPa/s)</th></tr></thead><tbody>{sweep_rows}</tbody></table>
<p class="caption">Table 7. The peak includes all grid samples and the exact valve closure event. {len(fast)} of {len(s["sweep"])} closure times are at or below 2L/a and reach the Joukowsky rise; the sampled dp/dt of the 0 s step closure equals 2Δp_J/Δt, the one-step jump from p0 − Δp_J to p0 + Δp_J when the reflection returns, and so changes with the grid.</p>
<figure>{fig4}<figcaption>Figure 4. Peak pressure rise at 0.25 s intervals and the exact wave round trip. The plateau up to 2L/a is the Joukowsky rise; only closures slower than the wave round trip reduce the peak.</figcaption></figure>
<table><thead><tr><th>Valve quantity</th><th>Value</th><th>Unit</th><th>Basis</th></tr></thead><tbody>{valve_rows}</tbody></table>
<p class="caption">Table 8. Liquid and gas valve sizing and closure-law values in the dimensionless unit set.</p>
<details><summary>Canonical calculation data</summary><pre>{html.escape(json_text(data))}</pre></details>
<h2 id="s8">8. Limits / NOT_EVALUATED and review findings</h2>
<p>Corrected in this revision, each with a test that fails on the reviewed revision [F]:</p>
<ul><li>F1. <code>pfd_avg_1oo1</code> and <code>pfd_avg_1oo2</code> accepted NaN and infinity for λ_DU and the proof-test interval, because <code>nan &lt;= 0</code> is false, and returned a non-finite PFD. Both now refuse non-finite inputs with the input named.</li>
<li>F2. <code>classify_sil</code> converted the target with <code>int()</code>, so a target of 2.7 became SIL 2 and a PFD meeting only SIL 2 was reported as meeting it. A fractional target now raises; whole numbers, including 3.0, and <code>SIL</code> members are accepted as before.</li></ul>
<p>Open, recorded without changing the method:</p>
<ul><li>F3. <code>risk_reduction_factor</code> and <code>classify_sil</code> return RRF = infinity for a subnormal PFD such as 5e-324; the SIL is capped at 4, so the verdict is unaffected, but a non-finite number reaches the result.</li>
<li>F4. <code>gas_mass_capacity</code> has no final finite check: extreme inputs return an infinite mass rate, whereas <code>liquid_capacity</code> refuses an unrepresentable result.</li>
<li>F5. <code>overpressure_envelope</code> defaults detection and logic delays to zero, so omitting them understates the response time; a caller must state both.</li>
<li>F6. The sampled dp/dt from <code>simulate_surge</code> is grid-dependent for fast closures (Table 7) and is not a bounding rate for <code>overpressure_envelope</code>; the module docstring says so, but nothing in the API prevents passing it.</li></ul>
<p>Not evaluated: API 17O, IEC 61508 and IEC 61511 edition and clause compliance; architectural constraints, systematic capability, partial-stroke and diagnostic coverage; friction, line pack, cavitation and column separation; gas and multiphase transients; equipment-specific valve factors. The SIL band attribution and the 1oo2 equation remain UNVERIFIED against the licensed standard text [A, section 3]; H1 and H2 establish the arithmetic and the time-average derivation only.</p>
<h2 id="s9">9. Way forward</h2>
<p>Project use needs vendor or OREDA-type failure rates with a stated β basis, a pressure-rise bound from a transient model that includes friction and the actual source, and measured valve stroke and logic times. F3 to F6 are small changes for a later revision; F5 needs a decision on whether zero delays should remain a default.</p>
<h2 id="s10">10. References and evidence</h2>
<ul><li>[S] {source_link(f"{PACKAGE}/sil_analysis.py")}: PFD, RRF and SIL band.</li>
<li>[P] {source_link(f"{PACKAGE}/overpressure.py")}: closure envelope.</li>
<li>[W] {source_link(f"{PACKAGE}/pressure_surge.py")}: wave speed, Joukowsky rise, characteristics solver.</li>
<li>[V] {source_link(f"{PACKAGE}/valve_sizing.py")}: valve sizing and closure laws; Emerson, Control Valve Handbook, sixth edition (2023), sections 5.5 and 5.8.2 to 5.9.3, pp. 113 to 117, as cited in the module.</li>
<li>[L] {source_link(LIMITS)}: limit comparison with 1e-9 relative equality.</li>
<li>[A] {source_link(PACK)}: module knowledge pack with source dispositions and open items.</li>
<li>[F] {source_link(FIX_TEST)}: tests of findings F1 and F2.</li>
<li>[T] {source_link(PACK_TEST)} and {source_link(SURGE_TEST)}: existing hand-calculation and surge tests.</li>
<li>[Q] {source_link(REPORT_TEST)}: hand checks, negative control, links and byte rebuild.</li>
<li>[H1] to [H5]: hand calculations in section 5.</li></ul>
<p>Source register bound by the manifest:</p><ul>{references}</ul>
<details id="changes-panel"><summary>Change history</summary><pre>{html.escape(json_text(CHANGES))}</pre><a href="changes.json">Machine-readable change history</a></details>
<script id="calculation" type="application/json">{payload}</script>
</main></body></html>
'''


def readme():
    """Return the deterministic delivery guide."""
    return """# HIPPS module analysis

[index.html](index.html) inventories the public API of
`src/digitalmodel/subsea/hipps`, checks every reported number against an
independent hand calculation (PFD and SIL band, closure envelope, liquid surge
and valve sizing) and records review findings F1 and F2, which are corrected,
and F3 to F6, which are open. All inputs are synthetic; API 17O, IEC 61508 and
IEC 61511 qualification is `NOT_EVALUATED`.

## Rebuild

From the repository root, in the project test environment:

```sh
PYTHONPATH=src python scripts/reports/build_hipps_module_report.py --scratch <external-scratch> --output-dir docs/reports/modules/hipps
```

Scratch must be outside the checkout. Both arguments are required. The output
directory receives `index.html`, `results.json`, `changes.json`, `README.md`
and `manifest.json` only. Figures are inline SVG inside `index.html`.
[results.json](results.json) holds computed values at 13 significant digits.
[manifest.json](manifest.json) binds the delivered files, the builder and every
source file by SHA-256; it excludes itself. [changes.json](changes.json)
matches the revision table.

Run `tests/reporting/test_hipps_module_report.py`. Its expected values are
hand calculations, not builder output, so a coherently regenerated wrong value
fails even when every digest matches. A change to a bound source file requires
a rebuild.
"""


def build(scratch, output_dir):
    """Write deterministic deliverables, then bind their exact bytes."""
    data = canonical_results(calculate(scratch))
    output_dir = Path(output_dir)
    output_dir.mkdir(parents=True, exist_ok=True)
    outputs = {"index.html": render(data), "results.json": json_text(data),
               "changes.json": json_text(CHANGES), "README.md": readme()}
    for name, content in outputs.items():
        (output_dir / name).write_text(content, encoding="utf-8", newline="\n")
    manifest = {
        "schema_version": 1,
        "digest_convention": "SHA-256 over exact UTF-8 delivered bytes with LF line endings; manifest excludes itself.",
        "reviewed_source_revision": REVIEWED_REVISION,
        "generator": Path(__file__).resolve().relative_to(ROOT).as_posix(),
        "generator_sha256": hashlib.sha256(Path(__file__).read_bytes()).hexdigest(),
        "sources": {path: hashlib.sha256((ROOT / path).read_bytes()).hexdigest() for path in SOURCES},
        "artifacts": {name: hashlib.sha256((output_dir / name).read_bytes()).hexdigest() for name in outputs},
    }
    (output_dir / "manifest.json").write_text(json_text(manifest), encoding="utf-8", newline="\n")


def main():
    """Parse explicit calculation and delivery locations."""
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--scratch", type=Path, required=True)
    parser.add_argument("--output-dir", type=Path, required=True)
    args = parser.parse_args()
    build(args.scratch, args.output_dir)


if __name__ == "__main__":
    main()
