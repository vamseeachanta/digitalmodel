# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the field_development module report: water-injection pump power (#7104)."""

import argparse
import ast
import hashlib
import html
import json
import os
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/field_development"
CORE = ("facility_sizing.py",)
OUT = "docs/reports/modules/field_development_facility_sizing"
CHANGES = [{
    "revision": "A", "date": "2026-12-27",
    "change": (
        "Initial module report for field_development/facility_sizing.py: public API review "
        "of water_injection_pump_power and WaterInjectionPumpPower, worked by hand on a "
        "synthetic duty: 12 MPa x 0.25 m3/s = 3000 kW hydraulic and 4000 kW shaft at "
        "efficiency 0.75, with an efficiency sweep. Two fixes: finite inputs whose power "
        "overflows returned inf kW (F1) and now raise ValueError; a flow of -0.0 returned "
        "-0.0 kW (F2) and now returns 0.0. One open finding (F3)."
    ),
}, {
    "revision": "B", "date": "2026-12-28",
    "change": (
        "F3 fixed: the water_injection_pump_power docstring now names the TypeError that a "
        "boolean, text or None input raises from the shared validators; a test pins it for "
        "each argument. No result changes."
    ),
}]
SOURCES = [f"{PACKAGE}/{name}" for name in CORE] + [
    "src/digitalmodel/common/validate.py",
    "tests/field_development/test_facility_sizing.py",
    "tests/field_development/test_facility_sizing_inputs_7104.py",
    "scripts/reports/build_field_development_facility_sizing_module_report.py",
    "tests/reporting/test_field_development_facility_sizing_module_report.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "WaterInjectionPumpPower": ("-", "Frozen result: hydraulic_power_kw and shaft_power_kw, both in kW."),
    "water_injection_pump_power": ("flow_m3_s [m3/s, >= 0]; pressure_rise_pa [Pa, > 0, discharge minus "
                                   "suction]; efficiency [1, in (0, 1], pump only].",
                                   "hydraulic = delta_p x Q / 1000 kW; shaft = hydraulic / efficiency."),
}
# [H] synthetic duty; not equipment data, a pump selection or a default.
BASE = {"flow_m3_s": 0.25, "pressure_rise_pa": 12e6, "efficiency": 0.75}
SWEEP = (1.0, 0.85, 0.75, 0.5)


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def calculate():
    """Call the public API on the synthetic duty."""
    import math

    from digitalmodel.field_development.facility_sizing import water_injection_pump_power as power

    def refusal(*args):
        try:
            power(*args)
            return "accepted"
        except (TypeError, ValueError) as exc:
            return f"{type(exc).__name__}: {exc}"

    base = power(**BASE)
    zero = power(-0.0, BASE["pressure_rise_pa"], BASE["efficiency"])
    return {
        "inputs": BASE,
        "base": {"hydraulic_power_kw": base.hydraulic_power_kw, "shaft_power_kw": base.shaft_power_kw},
        "efficiency_sweep": [
            {"efficiency": e, "shaft_power_kw": power(BASE["flow_m3_s"], BASE["pressure_rise_pa"], e).shaft_power_kw}
            for e in SWEEP],
        "zero_flow": {"hydraulic_power_kw": zero.hydraulic_power_kw, "shaft_power_kw": zero.shaft_power_kw,
                      "hydraulic_sign": math.copysign(1.0, zero.hydraulic_power_kw)},
        "refusals": {
            "overflow_hydraulic": refusal(1e300, 1e300, 0.5),
            "overflow_shaft": refusal(1e300, 1e10, 1e-300),
            "zero_pressure": refusal(0.25, 0.0, 0.75),
            "efficiency_above_one": refusal(0.25, 12e6, 1.2),
            "boolean_flow": refusal(True, 12e6, 0.75),
        },
    }


def public_names():
    """Top-level public classes and functions of the core module, in file order."""
    names = []
    for module in CORE:
        tree = ast.parse((ROOT / PACKAGE / module).read_text(encoding="utf-8"))
        names += [n.name for n in tree.body
                  if isinstance(n, (ast.FunctionDef, ast.ClassDef)) and not n.name.startswith("_")]
    return names


def inventory_rows():
    """Bind the inventory to the core module's public definitions."""
    names = public_names()
    if set(names) != set(INVENTORY) or len(names) != len(INVENTORY):
        raise ValueError("Public API inventory has drifted from the core module")
    return "".join(
        f"<tr><td><code>{html.escape(n)}</code></td><td>{html.escape(INVENTORY[n][0])}</td>"
        f"<td>{html.escape(INVENTORY[n][1])} [S]</td></tr>" for n in names)


def render(data):
    """Render a self-contained report in the existing house typography."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    history = "".join(
        f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
        for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    b, r = data["base"], data["refusals"]
    sweep_rows = "".join(
        f"<tr><td>{row['efficiency']:.2f}</td><td>{row['shaft_power_kw']:.3f}</td></tr>"
        for row in data["efficiency_sweep"])
    refusal_rows = "".join(f"<tr><td>{esc(label)}</td><td>{esc(r[key])}</td></tr>" for label, key in (
        ("1e300 m3/s at 1e300 Pa (F1)", "overflow_hydraulic"),
        ("1e300 m3/s at 1e10 Pa, efficiency 1e-300 (F1)", "overflow_shaft"),
        ("Pressure rise 0 Pa", "zero_pressure"),
        ("Efficiency 1.2", "efficiency_above_one"),
        ("Flow True", "boolean_flow")))
    page = f"""<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>field_development module report: water-injection pump power</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>field_development module report: water-injection pump power</h1>
<p>Hydraulic and shaft power of a water-injection pump from a caller-supplied duty point, through the public API; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For a synthetic duty of 0.25 m<sup>3</sup>/s against a 12 MPa pressure rise at a pump efficiency of 0.75, <code>water_injection_pump_power</code> returns {b['hydraulic_power_kw']:.3f} kW hydraulic and {b['shaft_power_kw']:.3f} kW shaft power, equal to the hand values 12,000,000 &times; 0.25 / 1000 = 3000 kW and 3000 / 0.75 = 4000 kW [H, S, T].</p>
<p>Two defects are fixed. Finite inputs whose power overflows a float returned inf kW without an error (F1); they now raise ValueError. A flow of &minus;0.0 returned &minus;0.0 kW (F2); it now returns 0.0. Revision B fixes a third finding (F3): the docstring did not name the TypeError for a boolean, text or None input. The module selects no pump and bundles no duty; every number here is synthetic.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>This report covers <code>facility_sizing.py</code> in <code>src/digitalmodel/field_development</code>, one of the follow-up groups of issue #7104. The method converts a pump duty point to power. The caller supplies the required pressure rise and the pump efficiency at the duty point. Changes in kinetic and potential energy, and motor and drive losses, are outside the method [S]. Pump selection, curves, NPSH and the injection pressure itself are not covered.</p>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are synthetic [H]: a flow of 0.25 m<sup>3</sup>/s, a pressure rise of 12 MPa (discharge minus suction) and a pump efficiency of 0.75, with a sweep of the efficiency over 1.0, 0.85, 0.75 and 0.5. They imply no equipment, field or default.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>For steady incompressible flow the pressure work per unit volume is &Delta;p, so the hydraulic power is &Delta;p Q in W (Pa &middot; m<sup>3</sup>/s = N&middot;m/s), divided by 1000 for kW. The shaft power is the hydraulic power divided by the pump efficiency. The module docstring cites DOE, <i>Improving Pumping System Performance</i>, 2nd ed., section 1, "System Operating Costs", for the fluid power and pump efficiency, and NIST, <i>Metric (SI) Prefixes</i>, for kilo = 1000 [S]. Flow must be non-negative, pressure rise positive and efficiency in (0, 1], all finite; booleans and text raise TypeError from the shared validators [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 2. Top-level public names of facility_sizing.py.</p>
<h2 id="s5">5. Worked example</h2>
<p>Hydraulic power: 12,000,000 Pa &times; 0.25 m<sup>3</sup>/s = 3,000,000 W = 3000 kW (API {b['hydraulic_power_kw']:.3f} kW). Shaft power: 3000 / 0.75 = 4000 kW (API {b['shaft_power_kw']:.3f} kW) [H, S].</p>
<p>The shaft power varies inversely with the efficiency: 3000 kW at 1.0, 3000 / 0.85 = 3529.412 kW, 4000 kW at 0.75 and 6000 kW at 0.5 (Table 3) [H]. A flow of &minus;0.0 m<sup>3</sup>/s gives 0.0 kW for both powers (API {data['zero_flow']['hydraulic_power_kw']:.1f} kW, sign {data['zero_flow']['hydraulic_sign']:+.0f}) [H, T].</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/reporting/test_field_development_facility_sizing_module_report.py</code> writes the hand values out independently and checks them against the API replay and the committed <a href="results.json">results.json</a>. A shaft power with the efficiency applied the wrong way must fail the oracle, the report must rebuild byte for byte and the manifest digests must match [T]. <code>tests/field_development/test_facility_sizing_inputs_7104.py</code> holds the F1 and F2 tests; they failed on the unfixed code (3 failed, 1 passed). The existing <code>tests/field_development/test_facility_sizing.py</code> covers the input domain [T]. The comparator is a hand calculation of the same relation; no pump test or vendor curve is compared.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Efficiency [-]</th><th>Shaft power [kW]</th></tr></thead><tbody>{sweep_rows}</tbody></table>
<p class="caption">Table 3. Shaft power against pump efficiency for 0.25 m<sup>3</sup>/s at 12 MPa (synthetic).</p>
<table><thead><tr><th>Invalid input</th><th>Refusal</th></tr></thead><tbody>{refusal_rows}</tbody></table>
<p class="caption">Table 4. Refusals from water_injection_pump_power.</p>
<p><a href="results.json">results.json</a> keeps the unrounded API outputs.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> The inputs were checked for finiteness but the product was not: 1e300 m<sup>3</sup>/s at 1e300 Pa, or a 1e-300 efficiency, returned inf kW with no error. A non-finite hydraulic or shaft power now raises ValueError [S, T].</li>
<li><b>F2, fixed.</b> A flow of &minus;0.0 passed the non-negative check and returned &minus;0.0 kW, which prints as a negative power. The result is now 0.0 [S, T].</li>
<li><b>F3, fixed (revision B).</b> The docstring listed ValueError only, but a boolean, text or None input raises TypeError from the shared validators. The Raises section now names it, and a test pins the TypeError for each argument [S, T].</li>
<li>NOT_EVALUATED: the pressure rise for a given injection pressure, line losses and reservoir back-pressure; motor and drive efficiency; pump selection.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>A duty-point pressure from a cited injection pressure and line-loss calculation should precede any quoted pump power. The remaining #7104 groups include the layout and schematic modules, <code>benchmarks.py</code> and the subsea modules.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the arithmetic in section 5.</li>
<li>[S] Module source and its cited references (DOE pump guide, section 1; NIST SI prefixes); digests below.</li>
<li>[T] The test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
<h3>Continual improvement</h3>
<p>Compare the synthetic duty with a documented pump curve when one is available.</p>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>"""
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# field_development module report: water-injection pump power

The [module report](index.html) reviews
`src/digitalmodel/field_development/facility_sizing.py`: hydraulic power
delta_p x Q and shaft power hydraulic / efficiency for a caller-supplied
water-injection duty. It works a synthetic duty by hand and through the public
API (3000 kW hydraulic, 4000 kW shaft at efficiency 0.75). It fixes F1 (an
overflowing power returned inf kW) and F2 (a flow of -0.0 returned -0.0 kW),
and revision B fixes F3 (the docstring did not name the TypeError).

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_field_development_facility_sizing_module_report.py --output-dir docs/reports/modules/field_development_facility_sizing
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_field_development_facility_sizing_module_report.py` checks
the hand calculation against `results.json`, a byte-identical rebuild and the manifest.

Use a nonblank directory path. If any target exists, all five files must form
an intact earlier report. The builder checks the exact manifest bytes against
the four files and the source hashes recorded in the HTML before writing.
Keep review notes separately. To preserve edits, rebuild in a new directory.

## Continual improvement

Compare the synthetic duty with a documented pump curve when one is available.
"""


def _manifest_text(directory, outputs, sources):
    """Serialize the four report file digests and the source path-to-hash map."""
    return json_text({
        "schema_version": 1,
        "digest_convention": "SHA-256 over exact UTF-8 bytes with LF line endings; manifest excludes itself.",
        "sources": sources,
        "artifacts": {n: hashlib.sha256((directory / n).read_bytes()).hexdigest() for n in outputs},
    })


def _check_destination(directory, outputs):
    """Only replace an intact earlier delivery from this builder."""
    manifest = directory / "manifest.json"
    targets = [manifest, *(directory / name for name in outputs)]
    if not any(p.exists() or p.is_symlink() for p in targets):
        return
    conflict = FileExistsError(f"Unrelated or modified report files in {directory}")
    if any(p.is_symlink() or not p.is_file() or p.stat().st_nlink != 1 for p in targets):
        raise conflict
    # An intact older report can predate changes to the source files. Its
    # HTML records their hashes independently of the manifest being checked.
    try:
        page = (directory / "index.html").read_text(encoding="utf-8")
    except UnicodeDecodeError as exc:
        raise conflict from exc
    sources = dict(re.findall(
        r"<li><code>([^<]+)</code>; SHA-256: <code>([0-9a-f]{64})</code></li>", page))
    if sources.keys() != set(SOURCES):
        raise conflict
    expected = _manifest_text(directory, outputs, sources).encode("utf-8")
    if manifest.read_bytes() != expected:
        raise conflict


def build(output_dir):
    """Write to a nonblank text path or a path-like object returning one."""
    output_dir = os.fspath(output_dir)
    if not isinstance(output_dir, str):
        raise TypeError("output directory must be a text path")
    if not output_dir.strip():
        raise ValueError("output directory cannot be empty")
    data = calculate()
    output_dir = Path(output_dir)
    output_dir.mkdir(parents=True, exist_ok=True)
    outputs = {"index.html": render(data), "results.json": json_text(data),
               "changes.json": json_text(CHANGES), "README.md": README}
    _check_destination(output_dir, outputs)
    for name, text in outputs.items():
        (output_dir / name).write_text(text, encoding="utf-8", newline="\n")
    sources = {p: hashlib.sha256((ROOT / p).read_bytes()).hexdigest() for p in SOURCES}
    (output_dir / "manifest.json").write_text(
        _manifest_text(output_dir, outputs, sources), encoding="utf-8", newline="\n")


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
