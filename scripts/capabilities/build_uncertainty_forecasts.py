# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Build the synthetic fan/range sequence beside docs/api capability explorers.

One command: python scripts/capabilities/build_uncertainty_forecasts.py
Equations: NIST e-Handbook §4.4.3.1 and GPML (2006) ch.2 Alg.2.1.
All numeric scenario parameters are explicit synthetic inputs in workflow.json.
"""

from __future__ import annotations

import argparse
import hashlib
from html import escape
import json
from pathlib import Path
import re
from statistics import NormalDist

import numpy as np

ROOT = Path(__file__).resolve().parents[2]
ASSETS = Path(__file__).with_name("uncertainty_forecasts")
DATA = ASSETS / "workflow.json"
TEMPLATE = ASSETS / "page.html.template"
OUTPUT_REL = "docs/domains/asset-integrity"
PAGE_NAMES = ("uncertainty-fan", "uncertainty-ranges")


def line_fit(x, y):
    """NIST e-Handbook §4.4.3.1: b=Sxy/Sxx, a=ybar-b*xbar."""
    x, y = np.asarray(x, dtype=float), np.asarray(y, dtype=float)
    dx = x - x.mean()
    slope = dx @ (y - y.mean()) / (dx @ dx)
    return float(y.mean() - slope * x.mean()), float(slope)


def line_posterior(x, y, query, *, noise):
    """OLS mean and latent covariance with known synthetic Gaussian noise.

    From the LS normal equations (NIST §4.4.3.1), beta_hat=A*y,
    A=(X'X)^-1 X'; covariance=A*(sigma² I)*A'=sigma²(X'X)^-1.
    Propagate through query design matrix Q to obtain Q covariance Q'.
    No future-observation noise is added; the noise input is not estimated.
    """
    origin = np.mean(x)
    design = np.column_stack((np.ones(len(x)), np.asarray(x) - origin))
    target = np.column_stack((np.ones(len(query)), np.asarray(query) - origin))
    covariance = noise**2 * np.linalg.inv(design.T @ design)
    beta = np.linalg.solve(design.T @ design, design.T @ y)
    return target @ beta, target @ covariance @ target.T


def gp_posterior(x, y, query, *, prior_mean, amplitude, length, noise):
    """GPML (2006) ch.2, eqs.2.22-24, 2.30-31 and Algorithm 2.1.

    k(s,t)=amplitude² exp[-(s-t)²/(2 length²)]. K_y=K+noise² I.
    Subtract the fixed prior mean before conditioning and add it back.
    Returns latent covariance; far from data the mean reverts to prior_mean.
    """

    def kernel(a, b):
        return amplitude**2 * np.exp(
            -0.5 * ((np.asarray(a)[:, None] - np.asarray(b)) / length) ** 2
        )

    factor = np.linalg.cholesky(kernel(x, x) + noise**2 * np.eye(len(x)))
    cross = kernel(x, query)
    alpha = np.linalg.solve(
        factor.T, np.linalg.solve(factor, np.asarray(y) - prior_mean)
    )
    v = np.linalg.solve(factor, cross)
    mean = prior_mean + cross.T @ alpha
    covariance = kernel(query, query) - v.T @ v
    return mean, (covariance + covariance.T) / 2


def first_crossings(years, paths, threshold):
    """First downward threshold crossing, linear within supplied time grid.

    No crossing in the finite horizon is represented by infinity internally.
    This interpolation is a stated display approximation, not a failure model.
    """
    results = np.full(len(paths), np.inf)
    for i, path in enumerate(paths):
        hits = np.flatnonzero(path <= threshold)
        if not len(hits):
            continue
        j = hits[0]
        if j == 0:
            results[i] = years[0]
        else:
            fraction = (path[j - 1] - threshold) / (path[j - 1] - path[j])
            results[i] = years[j - 1] + fraction * (years[j] - years[j - 1])
    return results


def crossing_quantile(crossings, quantile):
    """Empirical inverse CDF by order statistic; retain right censoring.

    The smallest order statistic with cumulative fraction >=q is used;
    never condition on only the trajectories that cross the threshold.
    """
    value = np.sort(crossings)[max(0, int(np.ceil(quantile * len(crossings))) - 1)]
    return float(value) if np.isfinite(value) else None


def risk_cell(crossing, boundary, cutoffs, consequence):
    """Synthetic ordinal teaching rule, defined in workflow.json; not PoF."""
    if crossing is None:
        return None
    remaining = crossing - boundary
    row = 3 if remaining <= cutoffs[0] else (2 if remaining <= cutoffs[1] else 1)
    return [row, consequence]


def digest(value):
    """Hash canonical JSON content, independent of local file addresses."""
    return hashlib.sha256(
        json.dumps(value, sort_keys=True, allow_nan=False).encode()
    ).hexdigest()


def compute(parameters):
    """Retain readings, plotted arrays and crossing summaries for both methods."""
    p, f, gp = parameters["record"], parameters["forecast"], parameters["gp"]
    if parameters["status"] != "SYNTHETIC":
        raise ValueError("Only SYNTHETIC inputs are supported")
    years = np.arange(p["start_year"], p["end_year"] + 1, dtype=float)
    rng = np.random.Generator(np.random.PCG64(p["seed"]))
    readings = (
        p["initial_mm"]
        + p["loss_mm_per_year"] * (years - years[0])
        + rng.normal(0, p["noise_mm"], len(years))
    )
    # Round the generated readings before fitting: the retained record is the input.
    readings = readings.round(f["round_decimals"])
    query = np.arange(years[0], f["end_year"] + f["step_years"] / 2, f["step_years"])
    forecasts = query >= years[-1]
    z = NormalDist().inv_cdf((1 + f["coverage"]) / 2)
    # GPML ch.2: normal posterior central interval; nominal, not empirical coverage.
    models = {
        "OLS": line_posterior(years, readings, query, noise=p["noise_mm"]),
        "GP": gp_posterior(
            years,
            readings,
            query,
            prior_mean=gp["prior_mean_mm"],
            amplitude=gp["amplitude_mm"],
            length=gp["length_years"],
            noise=gp["noise_mm"],
        ),
    }
    methods = {}
    for name, (mean, cov) in models.items():
        sd = np.sqrt(np.maximum(np.diag(cov), 0))
        future_mean, future_cov = mean[forecasts], cov[np.ix_(forecasts, forecasts)]
        # GPML ch.2 Gaussian posterior sampling; tiny jitter is a declared numeric
        # input (workflow.json), not observation noise or an engineering coefficient.
        factor = np.linalg.cholesky(
            future_cov + f["jitter_mm2"] * np.eye(len(future_mean))
        )
        rng = np.random.Generator(np.random.PCG64(f["seed"]))
        paths = (
            future_mean + rng.standard_normal((f["paths"], len(future_mean))) @ factor.T
        )
        crossings = first_crossings(query[forecasts], paths, f["threshold_mm"])
        central = first_crossings(query[forecasts], [future_mean], f["threshold_mm"])[0]
        central = float(central) if np.isfinite(central) else None
        methods[name] = {
            "mean_mm": mean.round(f["round_decimals"]).tolist(),
            "lower_mm": (mean - z * sd).round(f["round_decimals"]).tolist(),
            "upper_mm": (mean + z * sd).round(f["round_decimals"]).tolist(),
            "crossing_mean": central,
            "crossing_5th": crossing_quantile(crossings, f["quantiles"][0]),
            "crossing_95th": crossing_quantile(crossings, f["quantiles"][1]),
            "not_crossed_paths": int(np.isinf(crossings).sum()),
            "cell": risk_cell(
                central,
                years[-1],
                parameters["risk"]["cutoffs_years"],
                parameters["risk"]["consequence"],
            ),
        }
    a, b = line_fit(years - years[0], readings)
    return {
        "parameters": parameters,
        "record": [
            {
                "date": f"{int(year)}-01-01",
                "year": int(year),
                "thickness_mm": float(value),
            }
            for year, value in zip(years, readings)
        ],
        "boundary_year": int(years[-1]),
        "years": query.tolist(),
        "methods": methods,
        "line_intercept_at_start_mm": a,
        "line_slope_mm_per_year": b,
        "band": f"{f['coverage']:.0%} nominal pointwise latent trend interval; excludes future observations noise",
        "crossing_method": "First downward latent-path crossing from boundary; linear interpolation on quarter-year grid; empirical inverse-CDF 5th/95th percentiles over all paths, including censored paths. Not probability of failure.",
    }


def year_label(value, end):
    """Display one decimal year or the finite-horizon censoring statement."""
    return f"{value:.1f}" if value is not None else f"not crossed by {end}"


def fan_svg(data):
    """Original inline SVG; dimensions are layout choices, not model inputs."""
    years, methods = data["years"], data["methods"]
    low = min(min(m["lower_mm"]) for m in methods.values())
    high = max(max(m["upper_mm"]) for m in methods.values())
    bottom, top = np.floor(low), np.ceil(high)

    def x(t):
        return 65 + 760 * (t - years[0]) / (years[-1] - years[0])

    def y(v):
        return 335 - 275 * (v - bottom) / (top - bottom)

    def point(t, v):
        return f"{x(t):.2f},{y(v):.2f}"

    items = [
        '<svg viewBox="0 0 900 410" role="img" aria-labelledby="fan-title fan-desc"><title id="fan-title">SYNTHETIC wall-thickness forecasts</title><desc id="fan-desc">Dots: readings. Solid blue: OLS. Dashed orange: GP. Shaded regions: nominal 90% latent trend bands. A vertical line marks the forecast boundary; a horizontal line marks the illustrative threshold.</desc>'
    ]
    for v in np.linspace(bottom, top, 6):
        items.append(
            f'<line class="grid" x1="65" x2="825" y1="{y(v):.2f}" y2="{y(v):.2f}"/><text x="57" y="{y(v):.2f}" text-anchor="end">{v:.1f}</text>'
        )
    for t in np.linspace(years[0], years[-1], 5):
        items.append(
            f'<text x="{x(t):.2f}" y="361" text-anchor="middle">{t:.0f}</text>'
        )
    for name, method in methods.items():
        coords = [point(t, v) for t, v in zip(years, method["lower_mm"])]
        coords += [
            point(t, v) for t, v in reversed(list(zip(years, method["upper_mm"])))
        ]
        items.append(f'<polygon class="{name} band" points="{" ".join(coords)}"/>')
        line = " ".join(point(t, v) for t, v in zip(years, method["mean_mm"]))
        items.append(f'<polyline class="{name} curve" points="{line}"/>')
    threshold = data["parameters"]["forecast"]["threshold_mm"]
    items.append(
        f'<line class="threshold" x1="65" x2="825" y1="{y(threshold):.2f}" y2="{y(threshold):.2f}"/><text x="825" y="{y(threshold) - 8:.2f}" text-anchor="end">Illustrative threshold {threshold:.1f} mm</text>'
    )
    boundary = x(data["boundary_year"])
    items.append(
        f'<line class="boundary" x1="{boundary:.2f}" x2="{boundary:.2f}" y1="50" y2="335"/><text x="{boundary + 5:.2f}" y="30">Observed | Forecast</text>'
    )
    for record in data["record"]:
        items.append(
            f'<circle class="reading" cx="{x(record["year"]):.2f}" cy="{y(record["thickness_mm"]):.2f}" r="4"/>'
        )
    items.append(
        '<text x="440" y="397" text-anchor="middle">Calendar year</text><text x="16" y="205" transform="rotate(-90 16 205)" text-anchor="middle">Wall thickness (mm)</text></svg>'
    )
    return "".join(items)


def range_svg(data):
    """Range bars on a common calendar axis; censoring stays explicit in table."""
    start, end = data["boundary_year"], data["years"][-1]

    def x(t):
        return 120 + 670 * (t - start) / (end - start)

    out = [
        '<svg viewBox="0 0 900 210" role="img" aria-labelledby="range-title"><title id="range-title">SYNTHETIC end-of-life ranges, 5th to 95th percentile latent-path crossings</title>'
    ]
    for i, (name, method) in enumerate(data["methods"].items()):
        yy = 55 + i * 65
        a, b = method["crossing_5th"], method["crossing_95th"]
        out.append(f'<text x="40" y="{yy}">{name}</text>')
        if a is not None:
            out.append(
                f'<line class="{name} range" x1="{x(a):.2f}" x2="{x(b if b is not None else end):.2f}" y1="{yy}" y2="{yy}"/>'
            )
        if method["crossing_mean"] is not None:
            out.append(
                f'<circle class="reading" cx="{x(method["crossing_mean"]):.2f}" cy="{yy}" r="6"/>'
            )
    for t in np.linspace(start, end, 5):
        out.append(f'<text x="{x(t):.2f}" y="175" text-anchor="middle">{t:.0f}</text>')
    out.append(
        '<text x="450" y="205" text-anchor="middle">Crossing calendar year · dot = mean-curve crossing</text></svg>'
    )
    return "".join(out)


def matrix_html(data):
    """Label each synthetic ordinal cell; methods label movement redundantly."""
    rows = [
        '<table class="matrix"><caption>SYNTHETIC / ILLUSTRATIVE likelihood × consequence</caption><thead><tr><th>Likelihood ↓ / Consequence →</th><th>1 Low</th><th>2 Medium</th><th>3 High</th></tr></thead><tbody>'
    ]
    for r, label in ((3, "High"), (2, "Medium"), (1, "Low")):
        rows.append(f"<tr><th>{r} {label}</th>")
        for c in (1, 2, 3):
            names = [
                f'<strong data-method="{name}" data-cell="{r}-{c}">{name}</strong>'
                for name, result in data["methods"].items()
                if result["cell"] == [r, c]
            ]
            rows.append(
                f'<td class="{"highlight" if names else ""}">{" + ".join(names) if names else "—"}</td>'
            )
        rows.append("</tr>")
    rows.append("</tbody></table>")
    return "".join(rows)


def build(data_path=DATA, output_dir=None):
    """Render two standalone pages and input/output digest manifests."""
    parameters = json.loads(Path(data_path).read_text(encoding="utf-8"))
    data = compute(parameters)
    output = ROOT / OUTPUT_REL if output_dir is None else Path(output_dir)
    output.mkdir(parents=True, exist_ok=True)
    f = parameters["forecast"]
    records = "".join(
        f"<tr><td>{row['date']}</td><td>{row['thickness_mm']:.3f}</td></tr>"
        for row in data["record"]
    )
    rows = "".join(
        "<tr><th>"
        + name
        + "</th>"
        + "".join(
            f"<td>{year_label(m[key], f['end_year'])}</td>"
            for key in ("crossing_mean", "crossing_5th", "crossing_95th")
        )
        + f"<td>{m['not_crossed_paths']} / {f['paths']}</td></tr>"
        for name, m in data["methods"].items()
    )
    provenance = "".join(
        f"<p><strong>{escape(key.replace('_', ' '))}:</strong> {escape(str(value))}</p>"
        for key, value in parameters["provenance"].items()
    )
    embedded = (
        json.dumps(data, indent=2, ensure_ascii=False, allow_nan=False)
        .replace("<", "\\u003c")
        .replace("&", "\\u0026")
    )
    for name in PAGE_NAMES:
        is_fan = name == PAGE_NAMES[0]
        content = (
            '<div class="plot-scroll" tabindex="0" role="region" aria-label="Forecast plot">'
            + fan_svg(data)
            + "</div>"
            if is_fan
            else '<div class="comparison"><div>'
            + '<div class="plot-scroll" tabindex="0" role="region" aria-label="Crossing range plot">'
            + range_svg(data)
            + "</div>"
            + "</div><div>"
            + matrix_html(data)
            + "</div></div>"
        )
        replacements = {
            "@@TITLE@@": "Wall-thickness forecast analysis"
            if is_fan
            else "End-of-life range and illustrative risk analysis",
            "@@CHART@@": content,
            "@@DATA@@": embedded,
            "@@READINGS@@": records,
            "@@RESULTS@@": rows,
            "@@PROVENANCE@@": provenance,
            "@@PARAMETERS@@": escape(json.dumps(parameters, indent=2)),
            "@@RISK@@": escape(
                parameters["risk"]["likelihood_assumption"]
                + " "
                + parameters["risk"]["consequence_assumption"]
            ),
            "@@SLOPE@@": f"{data['line_slope_mm_per_year']:.3f}",
            "@@INTERCEPT@@": f"{data['line_intercept_at_start_mm']:.3f}",
        }
        record, gp = parameters["record"], parameters["gp"]
        replacements.update(
            {
                "@@REVISION@@": escape(parameters["revision"]),
                "@@DATE@@": escape(parameters["date"]),
                "@@START@@": str(record["start_year"]),
                "@@BOUNDARY@@": str(record["end_year"]),
                "@@HORIZON@@": str(f["end_year"]),
                "@@THRESHOLD@@": f"{f['threshold_mm']:.1f}",
                "@@COVERAGE@@": f"{f['coverage']:.0%}",
                "@@PRIOR@@": f"{gp['prior_mean_mm']:.1f}",
                "@@LENGTH@@": f"{gp['length_years']:.1f}",
                "@@AMPLITUDE@@": f"{gp['amplitude_mm']:.1f}",
                "@@GP_NOISE@@": str(gp["noise_mm"]),
                "@@PATHS@@": f"{f['paths']:,}",
                "@@STEP@@": str(f["step_years"]),
                "@@PATH_SEED@@": str(f["seed"]),
                "@@RECORD_SEED@@": str(record["seed"]),
                "@@EQUATION@@": escape(
                    f"thickness = {record['initial_mm']} + ({record['loss_mm_per_year']})"
                    f" × (year − {record['start_year']}) + independent Normal(0, {record['noise_mm']}) mm."
                ),
            }
        )
        page = re.sub(
            r"@@[A-Z_]+@@",
            lambda m: replacements[m[0]],
            TEMPLATE.read_text(encoding="utf-8"),
        )
        path = output / f"{name}.html"
        path.write_text(page, encoding="utf-8", newline="\n")
        inputs = (Path(__file__), TEMPLATE, Path(data_path))
        hashes = {
            p.relative_to(ROOT).as_posix()
            if p.is_relative_to(ROOT)
            else p.name: hashlib.sha256(p.read_bytes()).hexdigest()
            for p in inputs
        }
        hashes[f"{OUTPUT_REL}/{path.name}"] = hashlib.sha256(
            path.read_bytes()
        ).hexdigest()
        manifest = {
            "parameters": parameters,
            "provenance": parameters["provenance"],
            "record_sha256": digest(data["record"]),
            "threshold_sha256": digest(f["threshold_mm"]),
            "method": data["crossing_method"],
            "band": data["band"],
            "plotted_arrays": data,
            "sha256": hashes,
        }
        (output / f"{name}.manifest.json").write_text(
            json.dumps(
                manifest, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False
            )
            + "\n",
            encoding="utf-8",
            newline="\n",
        )


def main():
    """Build with NumPy only, from committed inputs or explicit replacements."""
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--data", type=Path, default=DATA)
    parser.add_argument("--output-dir", type=Path)
    args = parser.parse_args()
    build(args.data, args.output_dir)


if __name__ == "__main__":
    main()
