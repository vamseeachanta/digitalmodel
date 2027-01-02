# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the uncertainty module report (#7114)."""

import argparse
import ast
import hashlib
import html
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/uncertainty"
OUT = "docs/reports/modules/uncertainty"
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report: code review, hand-calculated worked example "
        "(fixed design through run_matrix with percentiles, standardized "
        "regression coefficients and Spearman ranks) and a Latin Hypercube "
        "Arps decline study checked row by row against the closed form. "
        "run_matrix accepted a Python bool output as a number (True "
        "summarised as 1.0) while numpy.bool_ was refused; a boolean output "
        "now raises ValueError."
    ),
}, {
    "revision": "B", "date": "2026-12-27",
    "change": (
        "Screening compares the metric in double precision to retain the threshold. "
        "Constant predictors have no standardized rank. The coefficient identity "
        "requires independent standardized columns."
    ),
}]
SOURCES = [
    f"{PACKAGE}/{name}" for name in (
        "__init__.py", "analytics.py", "config.py", "distributions.py", "doe.py",
        "evaluator.py", "plots.py", "study.py", "docs/agent-pack.md",
    )
] + [
    "src/digitalmodel/marine_ops/arps.py",
    "scripts/reports/build_uncertainty_module_report.py",
    "tests/reporting/test_uncertainty_module_report.py",
    "tests/uncertainty/test_evaluator.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "Evaluator": ("-", "Protocol: run(sample) returns a mapping of scalar outputs."),
    "Prior": ("Name; uniform, normal, lognormal or triangular with its parameters.", "Validated prior; frozen() gives the scipy distribution and ppf() maps unit quantiles."),
    "StudyResult": ("-", "Run matrix, percentiles, tornado, Spearman table and screening fraction."),
    "UncertaintyStudy": ("Priors, design, evaluator and outputs.", "Validated study front door."),
    "fan": ("Run matrix; step columns; three percentiles.", "Percentile row per step column."),
    "load_study": ("YAML path.", "UncertaintyStudy."),
    "percentile_summary": ("Run matrix; output column; percentiles.", "Percentiles of the output, numpy linear interpolation."),
    "resolve_evaluator": ("UncertaintyStudy.", "Built-in or dotted-path evaluator callable."),
    "run_matrix": ("Evaluator; sample matrix.", "Inputs plus finite scalar outputs per row; failures name the row."),
    "run_study": ("UncertaintyStudy.", "StudyResult."),
    "sample_lhs": ("Priors; sample count; seed.", "Latin Hypercube sample matrix mapped through the priors."),
    "sample_random": ("Priors; sample count; seed.", "Independent random sample matrix."),
    "spearman_ranks": ("Run matrix; inputs; output.", "Spearman rank correlation and p-value per input."),
    "tornado": ("Run matrix; inputs; output.", "Standardized regression coefficients ranked by magnitude."),
}
# [H] synthetic inputs, chosen for clean hand arithmetic; not a well, field or forecast.
INPUTS = {
    "fixed_design": {"a": [1.0, 2.0, 3.0, 4.0, 5.0], "b": [5.0, 3.0, 4.0, 1.0, 2.0]},
    "fixed_model": "y = 2 a + 0.5 b",
    "study": {
        "priors": [
            {"name": "qi", "dist": "uniform", "low": 800.0, "high": 1200.0},
            {"name": "decline", "dist": "triangular", "low": 0.0005, "mode": 0.001, "high": 0.002},
        ],
        "doe": {"method": "lhs", "n_samples": 50, "seed": 7},
        "evaluator": {"builtin": "arps_decline", "constants": {"b": 0.5, "days": 365.0}},
        "outputs": {"primary": "cumulative",
                    "screening": {"metric": "rate", "operator": ">=", "threshold": 600.0}},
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


def tidy(value):
    """Round floats to 12 significant digits so that BLAS last-digit differences
    between platforms (least squares, Latin Hypercube mapping) leave the bytes unchanged."""
    if isinstance(value, float):
        return float(f"{value:.12g}")
    if isinstance(value, dict):
        return {k: tidy(v) for k, v in value.items()}
    if isinstance(value, list):
        return [tidy(v) for v in value]
    return value


def records(frame):
    return [{k: float(v) for k, v in row.items()} for row in frame.to_dict(orient="records")]


def calculate():
    """Call the public API on the synthetic inputs."""
    import pandas as pd

    from digitalmodel.uncertainty import (
        UncertaintyStudy, percentile_summary, run_matrix, run_study, spearman_ranks, tornado)

    i = INPUTS
    runs = run_matrix(lambda s: {"y": 2.0 * s["a"] + 0.5 * s["b"]}, pd.DataFrame(i["fixed_design"]))
    torn = tornado(runs, ["a", "b"], "y")
    spear = spearman_ranks(runs, ["a", "b"], "y")
    result = run_study(UncertaintyStudy.model_validate(i["study"]))
    return tidy({
        "inputs": i,
        "fixed": {
            "y": [float(v) for v in runs["y"]],
            "percentiles": percentile_summary(runs, "y"),
            "tornado": [{"input": r["input"], "coefficient": float(r["coefficient"]),
                         "abs_rank": int(r["abs_rank"])} for r in torn.to_dict(orient="records")],
            "spearman": [{"input": r["input"], "coefficient": float(r["coefficient"])}
                         for r in spear.to_dict(orient="records")],
        },
        "study": {
            "runs": records(result.runs),
            "percentiles": result.percentiles,
            "tornado": [{"input": r["input"], "coefficient": float(r["coefficient"]),
                         "abs_rank": int(r["abs_rank"])} for r in result.tornado.to_dict(orient="records")],
            "spearman": [{"input": r["input"], "coefficient": float(r["coefficient"])}
                         for r in result.spearman.to_dict(orient="records")],
            "screening_fraction": result.screening_fraction,
        },
    })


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
    f, s = data["fixed"], data["study"]
    history = "".join(
        f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
        for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    fixed_rows = "".join(
        f"<tr><td>{a:g}</td><td>{b:g}</td><td>{y:.3f}</td></tr>"
        for a, b, y in zip(data["inputs"]["fixed_design"]["a"], data["inputs"]["fixed_design"]["b"], f["y"]))
    sens = "".join(
        f"<tr><td>{esc(t['input'])}</td><td>{t['coefficient']:.4f}</td><td>{t['abs_rank']}</td>"
        f"<td>{next(x['coefficient'] for x in f['spearman'] if x['input'] == t['input']):.4f}</td></tr>"
        for t in f["tornado"])
    study_sens = "".join(
        f"<tr><td>{esc(t['input'])}</td><td>{t['coefficient']:.4f}</td><td>{t['abs_rank']}</td>"
        f"<td>{next(x['coefficient'] for x in s['spearman'] if x['input'] == t['input']):.4f}</td></tr>"
        for t in s["tornado"])
    p, sp = f["percentiles"], s["percentiles"]
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Uncertainty module report</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Uncertainty module report</h1>
<p>Monte Carlo and Latin Hypercube sampling, evaluator dispatch and output summaries; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For the fixed five-row design and y = 2 a + 0.5 b, the public API gives P10 {p['p10']:.3f}, P50 {p['p50']:.3f} and P90 {p['p90']:.3f}. The standardized regression coefficients are {f['tornado'][0]['coefficient']:.4f} for a and {f['tornado'][1]['coefficient']:.4f} for b, and the Spearman ranks are 1.0000 and -0.8000 [H, S]. For the 50-sample Latin Hypercube Arps study, the cumulative volume at 365 days has P10 {sp['p10']:.0f}, P50 {sp['p50']:.0f} and P90 {sp['p90']:.0f} (rate units x days). A share of {s['screening_fraction']:.3f} of samples keeps a rate of at least 600 [S]. Every study row agrees with the Arps hyperbolic closed form, and the hand values in section 5 agree to a relative tolerance of 1e-11; results are stored to 12 significant digits so that a rebuild on another platform is byte-identical [T].</p>
<p>The code review found one defect, now fixed: <code>run_matrix</code> took a Python bool output as a number, so a pass/fail flag summarised as 1.0 or 0.0, while <code>numpy.bool_</code> was refused. Three further findings are recorded in section 8. The module propagates the priors the caller gives; it does not choose or justify a prior, and a percentile from it is a sample statistic, not a design value.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> samples priors by Latin Hypercube or independent random design, runs a built-in or dotted-path evaluator on each sample, and summarises one output by percentiles, standardized regression coefficients (tornado) and Spearman rank correlation [S]. The <a href="../../../../src/digitalmodel/uncertainty/docs/agent-pack.md">knowledge pack</a> lists scope and limits [W]. This report covers the public names in the package <code>__all__</code>, one fixed-design worked example and one sampled study.</p>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are synthetic [H]. They are not a well, a field or a production forecast.</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Fixed design a; b</td><td>1, 2, 3, 4, 5; 5, 3, 4, 1, 2</td><td>-</td><td>[H]</td></tr>
<tr><td>Fixed model</td><td>y = 2 a + 0.5 b</td><td>-</td><td>[H]</td></tr>
<tr><td>Prior qi</td><td>uniform 800 to 1200</td><td>rate units</td><td>[H]</td></tr>
<tr><td>Prior decline</td><td>triangular 0.0005, mode 0.001, 0.002</td><td>1/day</td><td>[H]</td></tr>
<tr><td>Constants b; days</td><td>0.5; 365</td><td>-; day</td><td>[H]</td></tr>
<tr><td>Design</td><td>Latin Hypercube, 50 samples, seed 7</td><td>-</td><td>[H]</td></tr>
<tr><td>Screening rule</td><td>rate &ge; 600</td><td>rate units</td><td>[H]</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>Percentiles use numpy linear interpolation between order statistics: the p-th percentile of n sorted values is at index p (n - 1) / 100. Tornado: inputs and output are z-scored with the population standard deviation and the coefficients solve the least-squares fit of the standardized output on the standardized inputs. For an exactly linear y = &Sigma; c<sub>k</sub> x<sub>k</sub> with nonzero output variance, the standardized input matrix must have full column rank for a unique solution (see F2). The coefficient then equals c<sub>k</sub> &sigma;<sub>k</sub> / &sigma;<sub>y</sub>. Spearman: Pearson correlation of ranks; without ties, 1 - 6 &Sigma; d<sup>2</sup> / (n (n<sup>2</sup> - 1)). Latin Hypercube: one sample in each of n equal-probability strata per input, mapped through the prior quantile function. Arps hyperbolic (Arps 1945): q = q<sub>i</sub> / (1 + b D t)<sup>1/b</sup> and N = q<sub>i</sub> / ((1 - b) D) (1 - (q / q<sub>i</sub>)<sup>1-b</sup>) [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Public names of the package (<code>__all__</code>).</p>
<h2 id="s5">5. Worked example</h2>
<p>y = 4.5, 5.5, 8.0, 8.5, 11.0. Sorted, P10 is at index 0.4: 4.5 + 0.4 x 1.0 = 4.900; P50 is 8.000; P90 is at index 3.6: 8.5 + 0.6 x 2.5 = 10.000. Both a and b are permutations of 1 to 5, so &sigma;<sub>a</sub> = &sigma;<sub>b</sub> = &radic;2. Their covariance is (-4 + 0 + 0 - 2 - 2) / 5 = -1.6, and var y = 4 x 2 + 0.25 x 2 + 2 x 2 x 0.5 x (-1.6) = 5.3. The coefficients are 2 &radic;2 / &radic;5.3 = 1.2287 for a and 0.5 &radic;2 / &radic;5.3 = 0.3072 for b. y ranks as a does, so the Spearman rank for a is 1. For b the rank differences are 4, 1, 1, -3 and -3, &Sigma; d<sup>2</sup> = 36, giving 1 - 216 / 120 = -0.8 [H].</p>
<p>Arps check for one sample, q<sub>i</sub> = 1000, D = 0.001/day, b = 0.5, t = 365 days: q = 1000 / 1.1825<sup>2</sup> = 715.151; with b = 0.5, (q / q<sub>i</sub>)<sup>0.5</sup> = 1 / 1.1825 = 0.845666, so N = 1000 / 0.0005 x (1 - 0.845666) = 308,668 rate units x days [H]. The report test applies the closed form to all 50 study rows.</p>
<table><thead><tr><th>a</th><th>b</th><th>y</th></tr></thead><tbody>{fixed_rows}</tbody></table>
<p class="caption">Table 4. Fixed design through <code>run_matrix</code>.</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/uncertainty/</code> covers prior validation, both designs, evaluator dispatch and failures, YAML round trips and the study summaries. <code>test_evaluator.py</code> now also refuses boolean outputs. <code>tests/reporting/test_uncertainty_module_report.py</code> repeats the hand oracle on the committed <a href="results.json">results.json</a>, checks every study row against the Arps closed form and the one-sample-per-stratum property of the qi design, rebuilds the report byte for byte and checks the manifest digests [T]. The comparator classes are hand arithmetic and an independent closed form; no second sampling library is compared.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Input</th><th>Standardized coefficient</th><th>Rank</th><th>Spearman</th></tr></thead><tbody>{sens}</tbody></table>
<p class="caption">Table 5. Fixed-design sensitivities of y.</p>
<table><thead><tr><th>Input</th><th>Standardized coefficient</th><th>Rank</th><th>Spearman</th></tr></thead><tbody>{study_sens}</tbody></table>
<p class="caption">Table 6. Sensitivities of the Arps cumulative volume at 365 days, 50-sample Latin Hypercube.</p>
<p>Displayed values are rounded; <a href="results.json">results.json</a> keeps unrounded API outputs and all 50 study rows.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> <code>run_matrix</code> accepted a Python bool output because bool is a Real subclass; True summarised as 1.0. <code>numpy.bool_</code> was already refused. Boolean outputs now raise ValueError [S, T].</li>
<li><b>F2, open.</b> <code>tornado</code> with perfectly correlated inputs returns the least-squares minimum-norm split without a warning: for a = 1, 2, 3, 4, b = 2 a and y = 1, 2, 3, 4.5 each input receives 0.4972 [S].</li>
<li><b>F3, open.</b> <code>percentile_summary</code> called directly on a column with a missing value returns NaN for every percentile; <code>run_study</code> refuses missing outputs before summarising [S].</li>
<li><b>F4, open.</b> The Spearman p-values from <code>spearman_ranks</code> assume independent samples; a Latin Hypercube design is stratified, so the p-values are indicative only [S].</li>
<li>NOT_EVALUATED: prior selection and justification, correlated priors, convergence of percentiles with sample count, variance-based (Sobol) sensitivity, and the use of any percentile as a design value.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>F2 is recommended to warn when the standardized input matrix is rank deficient. A convergence table (percentiles against sample count) should accompany any study that reports a P10 or P90. Priors for a project study need a cited basis; the module records them but does not check them.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the arithmetic in section 5.</li>
<li>[S] Module source, including <code>src/digitalmodel/marine_ops/arps.py</code>; digests below.</li>
<li>[W] <a href="../../../../src/digitalmodel/uncertainty/docs/agent-pack.md">Uncertainty knowledge pack</a>.</li>
<li>[T] The test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = f"""# Uncertainty module report

The [module report](index.html) reviews `{PACKAGE}`, works a fixed
five-row design by hand (percentiles, standardized regression coefficients,
Spearman ranks) and runs a 50-sample Latin Hypercube Arps decline study
checked row by row against the closed form. It records one fixed defect
(`run_matrix` accepted boolean outputs) and three open findings.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_uncertainty_module_report.py --output-dir {OUT}
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_uncertainty_module_report.py` checks the hand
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
