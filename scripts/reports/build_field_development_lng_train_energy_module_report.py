# Copyright (c) 2026 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the field_development module report: LNG train energy and mass balance (#7104)."""

import argparse
import ast
import hashlib
import html
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/field_development"
CORE = ("lng_train_energy.py",)
OUT = "docs/reports/modules/field_development_lng_train_energy"
INPUTS = "tests/field_development/data/lng_typical_train_inputs.json"
CHANGES = [{
    "revision": "A", "date": "2026-12-28",
    "change": (
        "Initial module report for field_development/lng_train_energy.py: public API review "
        "of Cited, TrainBalance, train_balance, storage_hours, cargoes_per_year and run_inputs, "
        "worked by hand on the synthetic docstring case (1000 t/h, 250 MW, 45 t/h) and on the "
        "repository's cited two-train input set (175 MW per train, 350 MW plant, 126.144 h of "
        "storage, 128.452 cargoes a year). Two fixes: finite inputs whose rate, power or count "
        "overflows returned inf or nan (F1) and now raise ValueError; a source that is not text "
        "was accepted as a citation, None as the text 'None' (F2), and now raises TypeError."
    ),
}, {
    "revision": "B", "date": "2026-12-28",
    "change": (
        "F3 fixed: run_inputs raised a bare KeyError such as KeyError('cargo_m3') for a "
        "missing input, after the train balance had been worked. It now checks the ten inputs "
        "first and raises ValueError naming every missing one, ValueError for an input without "
        "'value' and 'source', and TypeError for an input set that is not a mapping. The worked "
        "values are unchanged."
    ),
}]
SOURCES = [f"{PACKAGE}/{name}" for name in CORE] + [
    "src/digitalmodel/common/validate.py",
    INPUTS,
    "tests/field_development/test_field_input_domains.py",
    "tests/field_development/test_lng_train_energy_7104.py",
    "scripts/reports/build_field_development_lng_train_energy_module_report.py",
    "tests/reporting/test_field_development_lng_train_energy_module_report.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "Cited": ("value [> 0, finite]; source [text, not blank].",
              "A value with its citation; refuses a non-text source (TypeError) and a blank one."),
    "TrainBalance": ("-", "Frozen result: capacity_mtpa, lng_t_per_h, shaft_power_mw, fuel_heat_mw, "
                          "fuel_t_per_h, fuel_share_of_feed and the citations."),
    "train_balance": ("capacity_mtpa [Mt/a]; stream_days [d, <= 366]; specific_power_kwh_per_t [kWh/t]; "
                      "driver_efficiency [1, < 1]; lng_lhv_mj_per_kg [MJ/kg]; all Cited.",
                      "m = C 1e9 / (24 D) kg/h; P = m w / 1e3 kW; Q = P / eta; m_f = 3.6 Q / LHV kg/h; "
                      "share = m_f / (m + m_f)."),
    "storage_hours": ("working_volume_m3 [m3]; lng_density_kg_m3 [kg/m3], both Cited; lng_t_per_h [t/h].",
                      "V rho / 1e3 / rate, hours."),
    "cargoes_per_year": ("capacity_mtpa [Mt/a]; cargo_m3 [m3]; lng_density_kg_m3 [kg/m3]; all Cited.",
                         "C 1e9 / (V_ship rho), cargoes a year."),
    "run_inputs": ("dict of {value, source} items: trains, capacity_mtpa_per_train, stream_days, "
                   "specific_power_kwh_per_t, driver_efficiency, lng_lhv_mj_per_kg, lng_density_kg_m3, "
                   "tanks, tank_volume_m3, cargo_m3.",
                   "Per-train balance, plant shaft power, storage hours and cargoes a year, with the inputs."),
    "main": ("inputs JSON path; --out path.", "Command line: prints the run_inputs summary and writes JSON."),
}
# [H] synthetic docstring case; chosen for arithmetic only.
SYNTHETIC = {"capacity_mtpa": 8.76, "stream_days": 365, "specific_power_kwh_per_t": 250,
             "driver_efficiency": 0.4, "lng_lhv_mj_per_kg": 50}


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def calculate():
    """Call the public API on the synthetic case and the cited two-train input set."""
    from dataclasses import asdict

    from digitalmodel.field_development.lng_train_energy import (
        Cited, cargoes_per_year, run_inputs, storage_hours, train_balance)

    def synthetic(value):
        return Cited(value, "synthetic")

    def refusal(call):
        try:
            call()
            return "accepted"
        except (TypeError, ValueError) as exc:
            return f"{type(exc).__name__}: {exc}"

    def balance(**overrides):
        args = {k: synthetic(v) for k, v in SYNTHETIC.items()}
        args.update({k: synthetic(v) for k, v in overrides.items()})
        return train_balance(**args)

    inputs = json.loads((ROOT / INPUTS).read_text(encoding="utf-8"))
    cited = run_inputs(inputs)
    no_source = json.loads((ROOT / INPUTS).read_text(encoding="utf-8"))
    no_source["stream_days"]["source"] = None
    synth = asdict(balance())
    synth.pop("citations")
    return {
        "synthetic_inputs": SYNTHETIC,
        "synthetic": synth,
        "cited": {
            "input_file": INPUTS,
            "trains": cited["trains"],
            "per_train": {k: v for k, v in cited["per_train"].items() if k != "citations"},
            "plant_shaft_power_mw": cited["plant_shaft_power_mw"],
            "storage_hours": cited["storage_hours"],
            "cargoes_per_year": cited["cargoes_per_year"],
        },
        "refusals": {
            "overflow_lng_rate": refusal(lambda: balance(capacity_mtpa=1e300)),
            "overflow_fuel_rate": refusal(lambda: balance(lng_lhv_mj_per_kg=1e-320)),
            "overflow_storage": refusal(lambda: storage_hours(
                working_volume_m3=synthetic(1e300), lng_density_kg_m3=synthetic(1e300), lng_t_per_h=1.0)),
            "source_none": refusal(lambda: Cited(5.0, None)),
            "run_inputs_source_none": refusal(lambda: run_inputs(no_source)),
            "run_inputs_missing_keys": refusal(lambda: run_inputs(
                {k: v for k, v in inputs.items() if k not in ("tanks", "cargo_m3")})),
            "run_inputs_bare_value": refusal(lambda: run_inputs(dict(inputs, cargo_m3=173000.0))),
            "blank_source": refusal(lambda: Cited(5.0, "  ")),
            "stream_days_367": refusal(lambda: balance(stream_days=367)),
            "efficiency_one": refusal(lambda: balance(driver_efficiency=1.0)),
            "boolean_capacity": refusal(lambda: Cited(True, "synthetic")),
            "cargoes_zero_density": refusal(lambda: cargoes_per_year(
                capacity_mtpa=synthetic(1.0), cargo_m3=synthetic(1.0), lng_density_kg_m3=synthetic(0.0))),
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
    s, c, r = data["synthetic"], data["cited"], data["refusals"]
    t = c["per_train"]
    inputs = json.loads((ROOT / INPUTS).read_text(encoding="utf-8"))
    input_rows = "".join(
        f"<tr><td><code>{esc(k)}</code></td><td>{esc(str(v['value']))}</td><td>{esc(v['source'])}</td></tr>"
        for k, v in inputs.items())
    result_rows = "".join(f"<tr><td>{esc(label)}</td><td>{value}</td><td>{esc(hand)}</td></tr>" for label, value, hand in (
        ("LNG rate per train [t/h]", f"{t['lng_t_per_h']:.3f}", "5e9 / 8760 / 1000 = 570.776"),
        ("Refrigeration shaft power per train [MW]", f"{t['shaft_power_mw']:.3f}", "570.776 x 306.6 / 1000 = 175.000"),
        ("Driver fuel heat per train [MW]", f"{t['fuel_heat_mw']:.3f}", "175 / 0.41 = 426.829"),
        ("Driver fuel per train [t/h]", f"{t['fuel_t_per_h']:.3f}", "426.829 x 3.6 / 50 = 30.732"),
        ("Fuel share of liquefaction feed [-]", f"{t['fuel_share_of_feed']:.6f}", "30.732 / (570.776 + 30.732) = 0.051091"),
        ("Plant shaft power, 2 trains [MW]", f"{c['plant_shaft_power_mw']:.3f}", "2 x 175 = 350.000"),
        ("Storage cover, 2 x 160,000 m3 [h]", f"{c['storage_hours']:.3f}", "320,000 x 450 / 1000 / 1141.553 = 126.144"),
        ("Cargoes a year, 173,000 m3 [-]", f"{c['cargoes_per_year']:.3f}", "1e10 / (173,000 x 450) = 128.452")))
    refusal_rows = "".join(f"<tr><td>{esc(label)}</td><td>{esc(r[key])}</td></tr>" for label, key in (
        ("Capacity 1e300 Mt/a (F1)", "overflow_lng_rate"),
        ("LHV 1e-320 MJ/kg (F1)", "overflow_fuel_rate"),
        ("Storage 1e300 m3 at 1e300 kg/m3 (F1)", "overflow_storage"),
        ("Cited source None (F2)", "source_none"),
        ("run_inputs with source null (F2)", "run_inputs_source_none"),
        ("run_inputs without tanks and cargo_m3 (F3)", "run_inputs_missing_keys"),
        ("run_inputs with cargo_m3 a bare number (F3)", "run_inputs_bare_value"),
        ("Blank source", "blank_source"),
        ("Stream days 367", "stream_days_367"),
        ("Driver efficiency 1.0", "efficiency_one"),
        ("Cited value True", "boolean_capacity"),
        ("LNG density 0 kg/m3", "cargoes_zero_density")))
    page = f"""<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>field_development module report: LNG train energy and mass balance</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>field_development module report: LNG train energy and mass balance</h1>
<p>Refrigeration power, driver fuel, storage cover and cargoes of an LNG liquefaction train from caller-supplied, cited inputs, through the public API; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For the repository's cited input set (two 5 Mt/a trains, 306.6 kWh/t, driver efficiency 0.41, LHV 50 MJ/kg), <code>run_inputs</code> returns {t['shaft_power_mw']:.3f} MW of refrigeration shaft power per train and {c['plant_shaft_power_mw']:.3f} MW for the plant, {t['fuel_t_per_h']:.3f} t/h of driver fuel per train ({t['fuel_share_of_feed']:.4f} of the liquefaction feed), {c['storage_hours']:.3f} h of storage cover and {c['cargoes_per_year']:.3f} cargoes a year. Each equals the hand value in Table 4 [H, S, T]. The synthetic docstring case gives {s['lng_t_per_h']:.3f} t/h, {s['shaft_power_mw']:.3f} MW and {s['fuel_t_per_h']:.3f} t/h, equal to 1000 t/h, 250 MW and 45 t/h by hand.</p>
<p>Three defects are fixed. Finite inputs whose rate, power, storage time or cargo count overflows a float returned inf or nan without an error (F1); they now raise ValueError. A source that is not text was accepted as a citation: <code>run_inputs</code> turned a null source into the text "None" (F2). <code>Cited</code> now raises TypeError for a non-text source. A missing input raised a bare KeyError (F3); revision B names every missing input in a ValueError. The fuel figure is a lower bound on plant fuel: only the refrigeration drivers are counted [S].</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>This report covers <code>lng_train_energy.py</code> in <code>src/digitalmodel/field_development</code>, one of the modules issue #7104 lists as not yet in a report. The module turns a nameplate capacity into the quantities that size an LNG plant: refrigeration compression power, driver fuel, storage cover and ship loadings. It holds no default data; every input is a caller value with a citation string, kept verbatim in the result [S]. Power generation, flare, end-flash and pre-treatment losses, boil-off, ship turnaround and train availability are outside the module.</p>
<h2 id="s3">3. Input basis</h2>
<p>The worked example uses <code>{esc(INPUTS)}</code>, the cited input set that <code>tests/field_development/test_field_input_domains.py</code> already uses (Table 2). The citations are the file's own; this run did not reopen the cited documents, so their locators are carried as recorded, not re-checked. The synthetic case uses 8.76 Mt/a, 365 stream days, 250 kWh/t, efficiency 0.4 and LHV 50 MJ/kg, chosen for arithmetic only [H].</p>
<table><thead><tr><th>Input</th><th>Value</th><th>Source as recorded in the input file</th></tr></thead><tbody>{input_rows}</tbody></table>
<p class="caption">Table 2. Cited two-train input set.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>For capacity C Mt/a over D stream days, the LNG rate is m = C &times; 10<sup>9</sup> / (24 D) kg/h. The refrigeration shaft power is m &times; w / 1000 kW for specific power w in kWh/t. The driver fuel heat rate is the shaft power over the driver efficiency, and the fuel mass rate is 3.6 Q / LHV kg/h (kW to MJ/h is &times; 3.6). The fuel share is m<sub>f</sub> / (m + m<sub>f</sub>). Storage cover is V &rho; / 1000 / rate hours, and cargoes a year are C &times; 10<sup>9</sup> / (V<sub>ship</sub> &rho;) [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Top-level public names of lng_train_energy.py.</p>
<h2 id="s5">5. Worked example</h2>
<p>Per train: 5 &times; 10<sup>9</sup> kg / 8760 h = 570,776.256 kg/h = 570.776 t/h. The specific power 306.6 kWh/t is the recorded 35 MW per Mt/a over 8760 h, so the shaft power is 570.776 &times; 306.6 / 1000 = 175.000 MW. The fuel heat rate is 175 / 0.41 = 426.829 MW and the fuel rate 426,829.268 &times; 3.6 / 50 = 30,731.707 kg/h = 30.732 t/h, a share of 30.732 / 601.508 = 0.051091 of the gas entering liquefaction [H, S].</p>
<p>Plant: two trains give 350.000 MW and 1141.553 t/h. Two 160,000 m<sup>3</sup> tanks at 450 kg/m<sup>3</sup> hold 144,000 t, which is 144,000 / 1141.553 = 126.144 h of full-rate output. 10 Mt/a over 173,000 m<sup>3</sup> &times; 450 kg/m<sup>3</sup> = 77,850 t a cargo gives 128.452 cargoes a year [H]. The API values are in Table 4.</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/reporting/test_field_development_lng_train_energy_module_report.py</code> writes the hand values out independently and checks them against the API replay and the committed <a href="results.json">results.json</a>. A shaft power with the efficiency applied to it must fail the oracle, the report must rebuild byte for byte and the manifest digests must match [T]. <code>tests/field_development/test_lng_train_energy_7104.py</code> holds the F1 and F2 tests; they failed on the unfixed code (10 failed, 1 passed). Its F3 tests failed on the revision A code (9 failed, 11 passed). The comparator is a hand calculation of the same relations; no plant data or process simulation is compared.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Quantity</th><th>API</th><th>Hand calculation</th></tr></thead><tbody>{result_rows}</tbody></table>
<p class="caption">Table 4. Cited two-train case through run_inputs against the hand calculation.</p>
<table><thead><tr><th>Invalid input</th><th>Refusal</th></tr></thead><tbody>{refusal_rows}</tbody></table>
<p class="caption">Table 5. Refusals from the public API.</p>
<p><a href="results.json">results.json</a> keeps the unrounded API outputs.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> The inputs were checked for finiteness but the products were not: a capacity of 1e300 Mt/a returned inf t/h and a nan fuel share, and a 1e-320 MJ/kg LHV returned inf t/h of fuel. <code>train_balance</code>, <code>storage_hours</code> and <code>cargoes_per_year</code> now raise ValueError for a non-finite result [S, T].</li>
<li><b>F2, fixed.</b> <code>Cited</code> called <code>.strip()</code> on the source, so a None source raised AttributeError, and <code>run_inputs</code> converted any source with <code>str()</code>, so a null source passed as the citation "None". <code>Cited</code> now raises TypeError for a source that is not text, and <code>run_inputs</code> passes the source unchanged [S, T].</li>
<li><b>F3, fixed (revision B).</b> <code>run_inputs</code> raised a bare KeyError, for example <code>KeyError('cargo_m3')</code>, for a missing input, after the train balance had been worked. It now checks the ten inputs first: a missing one raises "{esc(r['run_inputs_missing_keys'])}", an input without <code>value</code> and <code>source</code> raises ValueError, and an input set that is not a mapping raises TypeError. The worked values are unchanged [S, T].</li>
<li>NOT_EVALUATED: whether the recorded locators in the input file match their documents (not reopened in this run); power generation, flare, end-flash and pre-treatment fuel; boil-off; train availability and ship turnaround.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>The input file's citations should be reopened and their locators checked before the cited case is quoted as more than a worked example. The remaining #7104 groups include the layout and schematic modules, <code>benchmarks.py</code>, the subsea modules and <code>stranded_barrels.py</code>.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the arithmetic in section 5.</li>
<li>[S] Module source and the input file with its recorded citations; digests below.</li>
<li>[T] The test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>"""
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# field_development module report: LNG train energy and mass balance

The [module report](index.html) reviews
`src/digitalmodel/field_development/lng_train_energy.py`: refrigeration shaft
power, driver fuel, storage cover and cargoes a year of an LNG train from cited
inputs. It works the synthetic docstring case and the repository's cited
two-train input set by hand and through the public API (175 MW per train,
350 MW plant, 126.144 h of storage, 128.452 cargoes a year). It fixes F1 (an
overflowing result returned inf or nan) and F2 (a non-text source was accepted
as a citation).

Revision B fixes F3: `run_inputs` raised a bare KeyError for a missing input;
it now names every missing input in a ValueError before any work is done.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_field_development_lng_train_energy_module_report.py --output-dir docs/reports/modules/field_development_lng_train_energy
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_field_development_lng_train_energy_module_report.py` checks
the hand calculation against `results.json`, a byte-identical rebuild and the manifest.
"""


def _output_path(value):
    if isinstance(value, str) and not value.strip():
        raise ValueError("output directory must not be blank")
    return Path(value)


def build(output_dir):
    """Write deterministic artifacts and bind their bytes in a manifest."""
    output_dir = _output_path(output_dir)
    data = calculate()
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
    parser.add_argument("--output-dir", type=_output_path, required=True)
    build(parser.parse_args().output_dir)


if __name__ == "__main__":
    main()
