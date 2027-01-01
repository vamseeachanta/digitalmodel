# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the field_development module report: onshore rig capability screen and scoring (#7104)."""

import argparse
import ast
import hashlib
import html
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/field_development"
CORE = ("rig_capability.py",)
CHANGES = [{
    "revision": "A", "date": "2026-12-27",
    "change": (
        "Initial module report for field_development/rig_capability.py: public API review, "
        "the stage 1 required capability, the hard-gate screen and the weighted fit score of "
        "the four bundled rig classes for two synthetic well programmes, all worked by hand. "
        "Code change: walk speed, well-design values and scoring weights in assess are checked "
        "(F1 to F3); before, a NaN walk speed scored full pad mobility, a negative mud "
        "pressure made a gate every rig passed and a NaN weight gave a NaN fit score. No "
        "published value changes for finite, in-range inputs; four open findings are recorded."
    ),
}, {
    "revision": "B", "date": "2026-12-27",
    "change": (
        "Fixes F4: an unknown class key in source (for example the misspelt hp_flexrg) gave "
        "a rig with no capability values and no warning, which failed every numeric gate at "
        "0. resolve_rig now raises ValueError naming the key and the four known keys; a "
        "candidate without source is still built from its overrides. Results for the "
        "bundled classes are unchanged; three findings remain open."
    ),
}, {
    "revision": "C", "date": "2026-12-27",
    "change": (
        "Fixes F5 and F7. The fit is now the weighted mean of the unrounded dimension "
        "scores, rounded once; from scores rounded first, pad mobility 0.00014 and HT "
        "readiness 0.00004 at weights 1 and 3 gave 0.0 instead of 0.000065, which rounds "
        "to 0.0001. The rank of a qualified rig is now its own field, rank (None for a "
        "disqualified rig), and is no longer put into dimension_scores as _rank. The "
        "fit scores of the bundled classes in this report are unchanged; F6 stays open."
    ),
}]
SOURCES = [f"{PACKAGE}/{name}" for name in CORE] + [
    "src/digitalmodel/common/limits.py",
    "src/digitalmodel/common/validate.py",
    "scripts/reports/build_field_development_rig_capability_module_report.py",
    "tests/reporting/test_field_development_rig_capability_module_report.py",
    "tests/field_development/test_rig_capability_inputs_7104.py",
    "tests/field_development/test_rig_capability_scoring_7104.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "RequiredCapability": ("-", "Minimum hookload [lbf], drawworks [HP] and mud system [psi], and the equipment gates."),
    "RigAssessment": ("-", "Rig id, model, contractor, qualified flag, fail reasons, fit score [0-1], dimension scores and rank among qualified rigs (None if disqualified)."),
    "derive_required_capability": ("Programme dict: well design (heaviest string [lbf], mud pressure [psi]) or explicit gates.",
                                   "RequiredCapability; hookload gate max(1.25 x heaviest string, 750,000 lbf)."),
    "resolve_rig": ("Candidate dict: id, class key, overrides.", "Rig dict: class defaults merged with the overrides."),
    "screen_rig": ("Rig dict; RequiredCapability.", "List of unmet gates; empty when the rig qualifies."),
    "score_rig": ("Rig dict, RequiredCapability, finite nonnegative weights.", "Fit score [0-1] and five dimension scores [0-1]."),
    "assess": ("Programme dict with candidate rigs and optional weights.", "JSON-able summary, qualified rigs ranked by fit."),
    "router": ("Engine config dict.", "Config with the summary; writes the summary JSON file."),
}
# [H] synthetic programmes; no real well or field. Candidates are the four bundled class keys.
RIGS = ["hp_flexrig", "precision_st1500", "pten_apex", "nabors_pace_x800"]
CASES = {
    "light_string": {"program": {"well_design": {"heaviest_string_lbf": 500_000.0}}},
    "heavy_string": {"program": {"well_design": {"heaviest_string_lbf": 800_000.0}}},
    "light_string_any_pad": {"program": {"well_design": {"heaviest_string_lbf": 500_000.0}},
                             "required_capability": {"pad_capability": "any"}},
}


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def calculate():
    """Call the public API on the synthetic programmes with the four bundled rig classes."""
    from digitalmodel.field_development.rig_capability import assess

    cases = {}
    for name, cfg in CASES.items():
        out = assess({**cfg, "candidate_rigs": [{"id": r, "source": r} for r in RIGS]})
        cases[name] = {k: out[k] for k in ("required_capability", "scoring_weights",
                                            "n_candidates", "n_qualified", "ranked_rigs")}
    refused = {}
    for label, cfg in {
        "walk_speed_nan": {"candidate_rigs": [{"id": "r", "source": "hp_flexrig",
                                               "overrides": {"walk_speed_ft_hr": float("nan")}}]},
        "mud_psi_negative": {"program": {"well_design": {"mud_max_circulating_psi": -5.0}},
                             "candidate_rigs": []},
        "weight_nan": {"scoring_weights": {"pad_mobility": float("nan")},
                       "candidate_rigs": [{"id": "r", "source": "hp_flexrig"}]},
        "source_unknown": {"candidate_rigs": [{"id": "r", "source": "hp_flexrg"}]},
    }.items():
        try:
            assess(cfg)
            refused[label] = "accepted"
        except ValueError as exc:
            refused[label] = f"ValueError: {exc}"
    return {"inputs": {"rigs": RIGS, "cases": CASES}, "cases": cases, "refused_inputs": refused}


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
    from digitalmodel.field_development.rig_capability import RIG_CLASS_DEFAULTS

    class_rows = "".join(
        f"<tr><td><code>{esc(k)}</code></td><td>{RIG_CLASS_DEFAULTS[k]['hookload_lbf']:,.0f}</td>"
        f"<td>{RIG_CLASS_DEFAULTS[k]['drawworks_hp']:,.0f}</td><td>{RIG_CLASS_DEFAULTS[k]['mud_psi']:,.0f}</td>"
        f"<td>{esc(RIG_CLASS_DEFAULTS[k]['pad'])}</td><td>{RIG_CLASS_DEFAULTS[k]['walk_speed_ft_hr']:,.0f}</td>"
        f"<td>{RIG_CLASS_DEFAULTS[k]['ht_track_record']:.1f}</td></tr>" for k in RIGS)

    def case_rows(name):
        rows = []
        for r in data["cases"][name]["ranked_rigs"]:
            d = r["dimension_scores"]
            rank = "-" if r["rank"] is None else r["rank"]
            dims = ", ".join(f"{d[k]:.4f}" for k in ("capability_margin", "pad_mobility", "automation_digital",
                                                       "power_emissions", "ht_readiness")) if r["qualified"] else "-"
            reasons = "; ".join(r["fail_reasons"]) or "-"
            rows.append(f"<tr><td><code>{esc(r['rig_id'])}</code></td><td>{rank}</td><td>{r['fit_score']:.4f}</td>"
                        f"<td>{dims}</td><td>{esc(reasons)}</td></tr>")
        return "".join(rows)

    def gate(name):
        return data["cases"][name]["required_capability"]["min_hookload_lbf"]

    refused = "".join(f"<li><code>{esc(k)}</code>: {esc(v)}</li>" for k, v in data["refused_inputs"].items())
    head = "<tr><th>Rig class</th><th>Rank</th><th>Fit score</th><th>Margin, pad, automation, power, HT</th><th>Unmet gates</th></tr>"
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>field_development module report: onshore rig capability screen and scoring</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>field_development module report: onshore rig capability screen and scoring</h1>
<p>The required rig capability derived from a well programme, the hard-gate screen of candidate rigs and the weighted fit score of the rigs that pass, through the public API; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For a synthetic well with a 500,000 lbf heaviest string, the hookload gate is the 750,000 lbf floor, because 1.25 × 500,000 = 625,000 lbf is below it [H, S]. Three of the four bundled rig classes pass every gate. The assumed skidding configuration fails the walking-pad gate. The ranked fit scores 0.6500, 0.6456 and 0.6267 agree with a hand calculation from the class values and the default weights [H, T]. With an 800,000 lbf string the gate is 1,000,000 lbf, and only the class rated at exactly 1,000,000 lbf passes. Equality passes through <code>within_limit</code> [H, S].</p>
<p>The review found three input defects and fixed them, each with a test that failed on the unfixed code. A NaN walk speed scored full pad mobility (F1). A negative mud pressure made a gate that every rig passed (F2). A NaN weight gave a NaN fit score (F3). Revision B fixes a fourth: an unknown rig class key gave a rig with no values (F4). Revision C fixes F5 and F7; F6 remains open in section 8. The ranking depends on assumed HT readiness scores and synthetic equipment configurations. Actual rig capability is not established without individual specifications.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>This report covers <code>rig_capability.py</code> in <code>src/digitalmodel/field_development</code>, one of the follow-up groups listed for issue #7104 (stages 1 to 4 of the rig capability workflow, issue #821). <code>router</code> writes a file and is listed in the inventory but not exercised here. <code>hp_modu_supply.py</code> is a separate module and is not covered.</p>
<h2 id="s3">3. Input basis</h2>
<p>All programmes are synthetic [H]: heaviest string 500,000 lbf and 800,000 lbf, no mud pressure given (so the 7,500 psi floor applies), default gates (top drive, AC drive, walking pad, automation, data interoperability) and default weights 0.25, 0.20, 0.20, 0.15 and 0.20. A third case repeats the light string with <code>pad_capability="any"</code>. The candidates are the four bundled class keys with no overrides.</p>
<table><thead><tr><th>Class key</th><th>Hookload [lbf]</th><th>Drawworks [HP]</th><th>Mud system [psi]</th><th>Pad</th><th>Walk speed [ft/hr]</th><th>HT prior [0-1]</th></tr></thead><tbody>{class_rows}</tbody></table>
<p class="caption">Table 2. Bundled rig-class values read from RIG_CLASS_DEFAULTS. The HT priors are modelling assumptions [S]. With all four set to 0.2, <code>pten_apex</code> ranks first at 0.6456 for the light string [T].</p>
<p>Each case assumes a top drive, AC drive, automation, data interoperability and bi-fuel or grid power. The ST-1500 case assumes the <a href="https://iadc.org/wp-content/uploads/2020/08/2020_Super_Triple_1500HP.pdf">optional 7,500 psi system</a> is installed. The PACE-X case assumes skidding and zero walking speed to exercise the pad gate. The <a href="https://www.nabors.com/wp-content/uploads/2025/02/PACE-X-Rig-Brochure.pdf">PACE-X brochure</a> describes omnidirectional walking.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>Stage 1 sets the hookload gate to the explicit value or max(1.25 × heaviest string, 750,000 lbf). The mud gate is the explicit value, else the well's maximum circulating pressure, else 7,500 psi, and the drawworks gate defaults to 1,500 HP [S]. Stage 3 fails a rig on each unmet gate, with a numeric gate met when <code>within_limit(gate, value)</code>, so equality within a relative 1e-9 passes [S]. Stage 4 scores five dimensions, each from 0 to 1. Capability margin is the mean over the three numeric gates of min(1, max(0, (value − gate) / gate / 0.5)). Pad mobility is min(1, walk speed / 100 ft/hr). Automation and digital is 0.5 × automation + 0.5 × data interoperability. Power and emissions is 0.6 × AC + 0.4 × bi-fuel or grid power. HT readiness is the prior clipped to 0 to 1. Each dimension is rounded to 4 decimals. The fit is the weighted mean of the rounded dimensions, rounded to 4 decimals [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Top-level public names of rig_capability.py.</p>
<h2 id="s5">5. Worked example</h2>
<p>Light string, gates 750,000 lbf, 1,500 HP and 7,500 psi. <code>hp_flexrig</code> sits on all three gates, so its margin is 0. Its walk speed of 100 ft/hr gives pad mobility 1, and automation and power are both 1. With the HT prior at 0.5, fit = 0.25 × 0 + 0.20 × 1 + 0.20 × 1 + 0.15 × 1 + 0.20 × 0.5 = 0.6500 [H].</p>
<p><code>pten_apex</code>: hookload headroom (1,000,000 − 750,000) / 750,000 = 0.3333 gives 0.6667 after the 0.5 saturation. The margin is 0.6667 / 3 = 0.2222. Fit = 0.25 × 0.2222 + 0.55 + 0.20 × 0.2 = 0.64555, shown as {data["cases"]["light_string"]["ranked_rigs"][1]["fit_score"]:.4f} [H].</p>
<p><code>precision_st1500</code>: headroom 75,000 / 750,000 = 0.1 gives 0.2, so the margin is 0.0667. Fit = 0.25 × 0.0667 + 0.55 + 0.20 × 0.3 = 0.626675, shown as {data["cases"]["light_string"]["ranked_rigs"][2]["fit_score"]:.4f} [H]. The skidding assumption for <code>nabors_pace_x800</code> fails the pad gate. With <code>pad_capability="any"</code> it qualifies, and its walk speed of 0 gives fit = 0 + 0 + 0.20 + 0.15 + 0.20 × 0.2 = 0.3900 [H].</p>
<p>Heavy string: 1.25 × 800,000 = {gate("heavy_string"):,.0f} lbf. Only <code>pten_apex</code> (1,000,000 lbf) meets it, with zero hookload margin, so its fit is 0.55 + 0.04 = 0.5900 [H].</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/reporting/test_field_development_rig_capability_module_report.py</code> writes the class values, gates and weights out independently of the module. It checks every gate, qualified flag, unmet-gate list, dimension score and fit score against the API replay and the committed <a href="results.json">results.json</a>. A perturbed fit score must fail the oracle, the report must rebuild byte for byte and the manifest digests must match [T]. <code>tests/field_development/test_rig_capability_inputs_7104.py</code> holds the F1 to F4 tests. The comparator is a hand calculation on the same class values; no published rig assessment is compared.</p>
<h2 id="s7">7. Results</h2>
<table><thead>{head}</thead><tbody>{case_rows("light_string")}</tbody></table>
<p class="caption">Table 4. Light string (hookload gate {gate("light_string"):,.0f} lbf), walking pad required.</p>
<table><thead>{head}</thead><tbody>{case_rows("heavy_string")}</tbody></table>
<p class="caption">Table 5. Heavy string (hookload gate {gate("heavy_string"):,.0f} lbf), walking pad required.</p>
<table><thead>{head}</thead><tbody>{case_rows("light_string_any_pad")}</tbody></table>
<p class="caption">Table 6. Light string with any pad capability accepted.</p>
<p>Refused inputs after F1 to F4:</p><ul>{refused}</ul>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> <code>score_rig</code> read the walk speed with <code>float</code> alone. A NaN walk speed gave min(1, NaN) = 1, which is full pad mobility, and a negative walk speed gave a negative score. The walk speed must now be finite and at least zero [S, T].</li>
<li><b>F2, fixed.</b> <code>derive_required_capability</code> took the heaviest string and the mud pressure unchecked. A mud pressure of −5 psi became the gate, and every rig passed it. A NaN string load gave a NaN hookload gate. The string load must now be finite and at least zero, and a given mud pressure must be finite and positive [S, T].</li>
<li><b>F3, fixed.</b> Scoring weights were unchecked. A NaN weight gave a NaN fit score, and a negative weight could push the fit outside 0 to 1. Revision A checked weights in <code>assess</code>. Direct calls to <code>score_rig</code> now apply the same finite, nonnegative weight check [S, T].</li>
<li><b>F4, fixed in revision B.</b> An unknown class key in <code>source</code> gave a rig with no capability values and no warning. The rig failed every numeric gate at 0, so the cause showed only as "hookload 0 &lt; required". <code>resolve_rig</code> now raises ValueError naming the key and the known keys; a candidate without <code>source</code> is still built from its overrides [S, T].</li>
<li><b>F5, fixed in revision C.</b> The fit was computed from dimension scores already rounded to 4 decimals, so it carried a rounding error of up to 5e-5. Pad mobility 0.00014 and HT readiness 0.00004 at weights 1 and 3 gave 0.0001 / 4 = 0.000025, reported as 0.0, against (0.00014 + 3 &times; 0.00004) / 4 = 0.000065, reported as 0.0001. The fit now uses the unrounded scores and is rounded once; the reported dimension scores are still rounded to 4 decimals [S, T].</li>
<li><b>F6, open.</b> <code>mud_pump_total_hp</code> is bundled for every class but is not used by any gate or score [S].</li>
<li><b>F7, fixed in revision C.</b> <code>assess</code> added the integer <code>_rank</code> to <code>dimension_scores</code>, next to the 0 to 1 scores. Each ranked rig now carries <code>rank</code> (1 = best fit among qualified rigs, None if disqualified), and <code>dimension_scores</code> holds only the five scores [S, T].</li>
<li>NOT_EVALUATED: individual rig configurations and the 750,000 lbf, 1,500 HP and 7,500 psi super-spec floors attributed to a 10-K filing; the 1.25 hookload design factor, the 0.5 margin saturation, the 100 ft/hr walk saturation and the weights, which are unsourced judgement; <code>router</code>, which only writes a file.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>The super-spec floors and the class values should be checked against the cited filings and spec sheets before the screen is used outside education. The remaining #7104 groups include <code>hp_modu_supply.py</code>, <code>cost_estimation.py</code> and the concept-selection modules.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the arithmetic in section 5.</li>
<li>[S] Module source; digests below.</li>
<li>[T] The test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# field_development module report: onshore rig capability screen and scoring

The [module report](index.html) reviews
`src/digitalmodel/field_development/rig_capability.py`: the required rig
capability from a well programme, the hard-gate screen of candidate rigs and
the weighted fit score of the rigs that pass. It works two synthetic well
programmes with the four bundled rig classes by hand and through the public
API. Three input defects are fixed (F1 to F3); revision B fixes F4 (an
unknown rig class key is refused); revision C fixes F5 (the fit is taken
from unrounded scores) and F7 (the rank is its own field); F6 is open. The
equipment configurations and HT readiness scores are assumed.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_field_development_rig_capability_module_report.py --output-dir docs/reports/modules/field_development_rig_capability
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_field_development_rig_capability_module_report.py` checks
the hand calculation against `results.json`, a byte-identical rebuild and the manifest.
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
