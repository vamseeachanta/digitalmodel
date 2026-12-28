# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build a self-contained report by executing the documented public example.

Run with source imports available and --scratch pointing outside the checkout.
The public input is illustrative; no physical benchmark is inferred from it.
"""
import argparse
import copy
import csv
import hashlib
import html
import json
import math
import re
from pathlib import Path

import yaml

from digitalmodel.common import validate
from digitalmodel.common.limits import within_limit

ROOT = Path(__file__).resolve().parents[2]
EXAMPLE = "examples/workflows/vessel-seakeeping/input.yml"
DESTINATION = ROOT / "docs/reports/modules/vesselseakeeping"
CHANGES = [{"revision": "A", "date": "2026-10-21", "change":
            "The spectral operability method, illustrative calculation and limits of use are presented for initial assessment."},
           {"revision": "B", "date": "2026-10-24", "change":
            "The shared workflow test source digest is refreshed after unrelated test changes to restore exact report rebuilds; calculation inputs and results are unchanged."},
           {"revision": "C", "date": "2026-10-26", "change":
            "Provenance now records the dedicated rebuild test and independent calculation fixture instead of unrelated workflow assertions; a manifest binds the delivered files to their exact bytes."},
           {"revision": "D", "date": "2026-10-31", "change":
            "Sea-state result values in the calculation record are stored to 13 significant digits so the delivered bytes do not depend on last-bit floating-point differences between processors; displayed values are unchanged."},
           {"revision": "E", "date": "2026-11-04", "change":
            "Complete ordered output, finite scalar values and screening arithmetic are checked against independent input snapshots before reporting; returned summaries are copied to preserve the comparison basis."},
           {"revision": "F", "date": "2026-11-05", "change":
            "Occurrence weights are divided before conversion to percent so valid threshold equality is retained; independent literal and spectral boundary controls cover the correction."},
           {"revision": "G", "date": "2026-11-05", "change":
            "Occurrence weights are accumulated in input order to preserve the spectral engine's threshold disposition across Python versions; literal and spectral four-state controls retain authentic failed screening."},
           {"revision": "H", "date": "2026-11-13", "change":
            "The wave-spectrum module source digest is refreshed after the default frequency grid change; the workflow passes its own frequency grid, so calculation inputs and results are unchanged."},
           {"revision": "I", "date": "2026-12-05", "change":
            "The seakeeping module source digest is refreshed after the response is integrated on the union of the spectrum and RAO frequency grids with both factors interpolated by frequency; the example RAO grid is uniform and equals the spectrum grid, so calculation inputs and results are unchanged."},
           {"revision": "J", "date": "2026-12-18", "change":
            "The spectral engine now builds the wave spectrum with a step of at most 1% of the peak frequency instead of one point per response sample, and the example results are recalculated. The response sample count can still affect numerical integration near a criterion."},
           {"revision": "K", "date": "2026-12-19", "change":
            "The workflow summary now carries the upper operability bound, the not-evaluated share, its reason and a status, and each sea-state row carries the reason. The report checks the full key set and refuses bounded results; the example is fully evaluated, so its operability values are unchanged."},
           {"revision": "L", "date": "2026-12-19", "change":
            "The wave-spectrum module source digest is refreshed after the spectra refuse a non-finite height or period and a JONSWAP peakedness outside 1 to 7; the example inputs are within these ranges, so calculation inputs and results are unchanged."},
           {"revision": "M", "date": "2026-12-27", "change":
            "The overall disposition now uses joint operability: a sea state counts only when every component meets its criterion in it. In the example only roll fails, in the two higher sea states, so the joint operability equals the roll operability and the disposition is unchanged. The limitations now distinguish this sea-state joint screening from instantaneous joint exceedance probability, which is not calculated."},
           {"revision": "N", "date": "2026-12-28", "change":
            "The chart and table normalize occurrence weights for each component. The chart uses the component order and shows its criterion so repeated names stay distinct. Component and joint checks use the same rounding tolerance as the workflow."}]
SOURCES = [EXAMPLE, "examples/workflows/vessel-seakeeping/README.md",
           "src/digitalmodel/vessel_seakeeping/workflow.py",
           "src/digitalmodel/hydrodynamics/seakeeping.py",
           "src/digitalmodel/hydrodynamics/wave_spectra.py",
           "tests/hydrodynamics/test_seakeeping.py",
           "tests/reporting/test_vessel_seakeeping_module_report.py",
           "tests/reporting/test_seakeeping_report_contract.py",
           "tests/reporting/fixtures/vessel_seakeeping_hand_calculation.json"]


def validate_output(inputs, rows, summaries, status):
    """Require the complete ordered input basis and consistent screening evidence.

    Each named component needs one row per sea state, in input order. Heights,
    periods and criteria are positive. Amplitudes and weights are nonnegative,
    with positive total weight. Percentages lie in [0, 100]. All are finite.
    """
    if not isinstance(inputs, dict):
        raise ValueError("Report output needs the original input mapping")
    dofs, states = inputs.get("dofs"), inputs.get("sea_states")
    row_keys = {"dof", "unit", "hs", "tp", "probability", "criterion",
                "significant_amplitude", "operable", "not_evaluated_reason"}
    summary_keys = {"dof", "unit", "criterion", "operability_pct",
                    "operability_upper_pct", "not_evaluated_pct",
                    "not_evaluated_reason", "required_operability_pct",
                    "passes", "status"}
    if (any(not isinstance(records, list) or not records
            or any(not isinstance(record, dict) for record in records)
            for records in (dofs, states, rows, summaries))
            or len(rows) != len(dofs) * len(states) or len(summaries) != len(dofs)):
        raise ValueError("Report output has incomplete or surplus records")

    # The report presents fully evaluated screening only. A sea state outside
    # the RAO band leaves operability between two bounds, not determined.
    if any(row.get("not_evaluated_reason") != "" for row in rows) or any(
            summary.get("not_evaluated_pct") != 0 or summary.get("not_evaluated_reason") != ""
            or summary.get("status") == "not_evaluated" for summary in summaries):
        raise ValueError("Report output has sea states that were not evaluated")

    try:
        required = validate.in_range("required_operability_pct", inputs.get("required_operability_pct"),
                                     0, 100, low_inclusive=False)
        for dof in dofs:
            if any(not isinstance(dof.get(k), str) or not dof[k].strip() for k in ("name", "unit")):
                raise ValueError("Each component needs a name and unit")
            validate.positive("criterion", dof.get("criterion"))
        weights = []
        total_weight = 0.0
        for state in states:
            validate.positive("hs", state.get("hs"))
            validate.positive("tp", state.get("tp"))
            weight = validate.non_negative("probability", state.get("probability"))
            weights.append(weight)
            # Match the engine's ordered additions; sum() differs on Python 3.12.
            total_weight += weight
        validate.positive("total probability", total_weight)
        for row in rows:
            for key in ("hs", "tp", "probability", "criterion"):
                validate.finite(key, row.get(key))
            validate.non_negative("significant_amplitude", row.get("significant_amplitude"))
        for summary in summaries:
            validate.positive("criterion", summary.get("criterion"))
            for key in ("operability_pct", "operability_upper_pct", "not_evaluated_pct",
                        "required_operability_pct"):
                validate.in_range(key, summary.get(key), 0, 100)
    except (TypeError, ValueError) as exc:
        raise ValueError(f"Report output has invalid values: {exc}") from exc

    for index, (dof, summary) in enumerate(zip(dofs, summaries, strict=True)):
        if set(summary) != summary_keys:
            raise ValueError("Report output has invalid summary scalars or shape")
        subset = rows[index * len(states):(index + 1) * len(states)]
        operable_weight = 0.0
        for state, row, weight in zip(states, subset, weights, strict=True):
            expected = {"dof": dof["name"], "unit": dof["unit"],
                        "criterion": dof["criterion"], **state}
            if set(row) != row_keys or any(row[key] != value for key, value in expected.items()):
                raise ValueError("Report output has invalid values, shape or coordinate order")
            if row["operable"] is not within_limit(row["significant_amplitude"], dof["criterion"]):
                raise ValueError("Report output has a stale sea-state verdict")
            if row["operable"]:
                operable_weight += weight
        operability = (operable_weight / total_weight) * 100.0
        passes = within_limit(required, operability)
        if (summary["dof"] != dof["name"] or summary["unit"] != dof["unit"]
                or summary["criterion"] != dof["criterion"]
                or summary["required_operability_pct"] != required
                or not math.isclose(summary["operability_pct"], operability, rel_tol=0, abs_tol=1e-10)
                or summary["passes"] is not passes
                or summary["operability_upper_pct"] != summary["operability_pct"]
                or summary["status"] != ("pass" if passes else "fail")):
            raise ValueError("Report output has a stale summary or changed labels")
    # Joint operability: a sea state counts only when every component passes in it.
    joint_weight = 0.0
    for index, weight in enumerate(weights):
        if all(rows[k * len(states) + index]["operable"] for k in range(len(dofs))):
            joint_weight += weight
    joint = (joint_weight / total_weight) * 100.0
    expected_status = "pass" if within_limit(required, joint) else "fail"
    if status != expected_status:
        raise ValueError("Report output has a stale overall verdict")


def calculate(scratch):
    """Call the actual workflow, retaining output files outside the checkout."""
    from digitalmodel.vessel_seakeeping.workflow import router

    scratch = Path(scratch).resolve()
    if scratch == ROOT or ROOT in scratch.parents:
        raise ValueError("Calculation scratch must be outside the checkout")
    cfg = yaml.safe_load((ROOT / EXAMPLE).read_text())
    inputs = copy.deepcopy(cfg["vessel_seakeeping"])
    inputs.pop("vessel")
    inputs.pop("output_dir")
    cfg["vessel_seakeeping"]["output_dir"] = str(scratch)
    result = router(cfg)["vessel_seakeeping"]
    with Path(result["results_csv"]).open() as stream:
        reader = csv.DictReader(stream)
        columns = reader.fieldnames or []
        if len(columns) != 9 or len(set(columns)) != 9:
            raise ValueError("Report output has invalid CSV columns")
        raw = list(reader)
    rows = []
    for row in raw:
        if row.get("not_evaluated_reason") != "":
            # Not evaluated: no amplitude or verdict; validate_output refuses it.
            row.update(significant_amplitude=None, operable=None)
            rows.append(row)
            continue
        try:
            for key in ("hs", "tp", "probability", "significant_amplitude", "criterion"):
                row[key] = float(row[key])
        except (KeyError, TypeError, ValueError) as error:
            raise ValueError("Report output has invalid scalar values") from error
        if row.get("operable") not in ("True", "False"):
            raise ValueError("Report output has an invalid sea-state verdict")
        row["operable"] = row["operable"] == "True"
        rows.append(row)
    summaries = copy.deepcopy(result["dofs"])
    validate_output(inputs, rows, summaries, result["screening_status"])
    for row in rows:
        for key in ("hs", "tp", "probability", "significant_amplitude", "criterion"):
            # Thirteen significant digits keep the committed bytes independent of
            # last-bit summation differences between CPUs (relative error < 1e-12).
            row[key] = float(f"{float(row[key]):.13g}")
    return {"inputs": inputs, "rows": rows, "summary": summaries,
            "status": result["screening_status"]}


def result_row(row, total_weight):
    """Format every worked result directly from its returned value."""
    return (f'<tr><td>{html.escape(row["dof"])}</td><td>{row["hs"]:.1f}</td>'
            f'<td>{row["tp"]:.1f}</td><td>{row["probability"] / total_weight:.1%}</td>'
            f'<td>{row["significant_amplitude"]:.3f}</td>'
            f'<td>{row["criterion"]:.3f}</td><td>{html.escape(row["unit"])}</td>'
            f'<td>{"The criterion is met." if row["operable"] else "The criterion is exceeded."}</td>'
            '<td>[A, C]</td></tr>')


def summary_row(row):
    """Format operability and its required value from the workflow summary."""
    return (f'<tr><td>{html.escape(row["dof"])}</td>'
            f'<td>{row["operability_pct"]:.1f}</td>'
            f'<td>{row["required_operability_pct"]:.1f}</td>'
            f'<td>{"The requirement is met." if row["passes"] else "The requirement is not met."}</td>'
            '<td>[A, C]</td></tr>')


def render(scratch):
    """Write the report narrative once, around computed tables and figures."""
    data = calculate(scratch)
    summaries = "".join(summary_row(row) for row in data["summary"])
    total_weight = sum(state["probability"] for state in data["inputs"]["sea_states"])
    results = "".join(result_row(row, total_weight) for row in data["rows"])
    governing = min(data["summary"], key=lambda row: row["operability_pct"])
    g = html.escape(governing["dof"])
    pct = f'{governing["operability_pct"]:.1f}'
    required = f'{governing["required_operability_pct"]:.1f}'
    input_json = html.escape(json.dumps(data["inputs"], indent=2))
    provenance = "".join(f'<li>{html.escape(path)}; SHA-256: '
                         f'{hashlib.sha256((ROOT / path).read_bytes()).hexdigest()}</li>'
                         for path in SOURCES)
    # Reuse the existing report layout and canonical palette, inlined for delivery.
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text()
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(), flags=re.S)
    payload = json.dumps(data, sort_keys=True, allow_nan=False).replace("<", "\\u003c")
    changes = json.dumps(CHANGES).replace("<", "\\u003c")
    history = "".join(
        f'<tr><td>{html.escape(item["revision"])}</td><td>{html.escape(item["date"])}</td>'
        f'<td>{html.escape(item["change"])}</td></tr>' for item in CHANGES[1:]
    )
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Vessel seakeeping module analysis</title><style>{brand}\n{layout}</style></head>
<body class="hs-doc"><main class="wrap">
<header><h1>Vessel seakeeping module analysis</h1><p>Draft for client review</p>
<p>Frequency-domain motion screening from supplied response amplitudes and sea-state occurrence.</p></header>
<h2 id="s1">1. Executive Summary</h2>
<p>The vessel seakeeping module is a linear spectral operability calculator. Analysis is performed to determine motion criterion exceedance across an illustrative sea-state distribution; key results are summarized below.</p>
<ul><li>Screening against the supplied criteria is available.<ul><li>The governing component is {g}, with operability of {pct} % against a required {required} % [A, C]. These illustrative criteria are not operating limits for a physical hull.</li></ul></li>
<li>Engineering release remains conditional.<ul><li>Physical response accuracy is NOT_EVALUATED because measured motions, qualified response amplitudes and approved operating criteria are absent [B].</li></ul></li></ul>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>Change and cause</th></tr></thead>
<tbody><tr><td>A</td><td>2026-10-21</td><td>The method and illustrative calculation are presented to establish the scope and limits of motion screening.</td></tr>{history}</tbody></table>
<h2 id="s2">2. Introduction</h2>
<p>The purpose, scope and status of the analysis are presented in this section. The documented public example is evaluated through the module entry point, without generating hydrodynamic response amplitudes.</p>
<p>The main workflow converts supplied motion response amplitude operators and wave conditions into significant motion amplitudes, component operability and a governing disposition [B, C]. A response amplitude operator is the motion amplitude per unit incident wave amplitude. The example describes an illustrative floating hull; its response curves are not measured hull data.</p>
<h2 id="s3">3. Design Data and Basis</h2>
<p>The input basis is taken from the documented public example [A, B]. All response amplitudes, wave conditions, occurrence weights and criteria are ASSUMED - to be confirmed for physical use.</p>
<p>Heave is vertical translation; roll is rotation about the longitudinal axis; pitch is rotation about the transverse axis. Translational response amplitudes use metres per metre and rotational response amplitudes use degrees per metre. Response amplitude units must match the criterion units [C, D].</p>
<figure><svg viewBox="0 0 760 210" role="img" aria-label="Conceptual floating hull with incident waves, heave, roll and pitch; not a geometric model">
<path d="M25 118 Q45 96 65 118 T105 118 T145 118 T185 118 T225 118 T265 118 T305 118 T345 118 T385 118 T425 118 T465 118 T505 118 T545 118 T585 118 T625 118 T665 118 T705 118" fill="none" stroke="currentColor"/>
<path d="M255 100 L535 100 L510 157 L285 157 Z M310 100 L310 65 L465 65 L465 100" fill="var(--panel-2)" stroke="currentColor"/>
<path d="M395 37 L395 185 M385 50 L395 37 L405 50 M385 172 L395 185 L405 172" fill="none" stroke="currentColor"/>
<text x="415" y="40">Heave: vertical motion</text><text x="25" y="70">Incident irregular waves →</text>
<text x="255" y="200">Pitch: transverse rotation; roll: longitudinal rotation</text>
</svg><figcaption>Conceptual motion system; dimensions, heading and boundary conditions are not supplied [B].</figcaption></figure>
<p>A component is operable when its significant single amplitude does not exceed its supplied criterion. A sea state is jointly operable only when every component meets its criterion in it, and the occurrence-weighted joint operability must meet the supplied requirement [C]. Component operability is shown for each component; the joint value is never above the lowest of them. The limits are demonstration inputs, not limits established by a standard.</p>
<h2 id="s4">4. Analysis Methodology</h2>
<p>The response spectrum is formed by linear transfer of the wave spectrum [D]. Spectral integration and occurrence weighting are then applied independently to each component [C, D].</p>
<div class="eq">Sᵣ(ω) = |R(ω)|² Sη(ω); mₙ = ∫ ωⁿ Sᵣ(ω) dω; aₛ = 2√m₀ [D].</div>
<p>Here ω is angular frequency in radians per second, R is the response amplitude operator, Sη is wave elevation spectral density, Sᵣ is motion spectral density, n is the spectral moment order, m₀ is motion variance and aₛ is significant single amplitude. The coefficient in the amplitude expression is the implementation convention [D], based on narrow-band Gaussian response; it is not a peak-to-peak motion.</p>
<div class="eq">O = 100 × Σ pᵢ χ(aₛ,ᵢ ≤ c) / Σ pᵢ [D].</div>
<p>O is operability in percent, pᵢ is occurrence weight for sea state i, c is the component criterion and χ is the indicator of criterion satisfaction. The percentage conversion is definitional. Sea-state weights are normalized by their sum, so the result is a fraction of the supplied distribution rather than an annual weather forecast.</p>
<p>The selected wave spectrum is generated on a uniform angular-frequency grid between the supplied endpoints, with a step of at most 1% of the peak frequency [D, E]. Its integrated energy is normalized to the supplied significant wave height through mη = Hₛ²/16, where Hₛ is significant wave height and mη is elevation variance [E]. Trapezoidal integration is used. The normalization redistributes energy within the supplied band and does not establish spectral-tail convergence.</p>
<p>The published implementation is the equation source for this software analysis [C–E]. External standard editions and clauses have not been verified; conformity with a standard is NOT_EVALUATED. Empirical spectrum coefficients are not independently prescribed by this report.</p>
<h2 id="s5">5. Detailed Results</h2>
<p>The documented illustrative example is calculated by calling the module router [A–C]. The returned component operability is compared with the returned required percentage below.</p>
<table><thead><tr><th>Component</th><th>Operability (%)</th><th>Required (%)</th><th>Disposition</th><th>Source</th></tr></thead><tbody>{summaries}</tbody></table>
<p>The chart compares significant single amplitude with the supplied criterion. Each point represents one sea state; its peak period and occurrence are retained in the hover description.</p>
<label for="component">Motion component</label><select id="component"></select>
<figure><svg id="response-chart" viewBox="0 0 760 330" role="img" aria-label="Significant motion amplitude against significant wave height with criterion"></svg>
<figcaption>Significant motion amplitude against wave height; the dashed line is the illustrative criterion [A, C]. Select a component; hover or focus each point for values.</figcaption></figure>
<p>The governing component is {g}, with operability of {pct} % against a required {required} % [A, C]. These illustrative criteria are not operating limits for a physical hull.</p>
<h2 id="s6">6. Key Findings</h2>
<p>The calculation establishes software behavior for the supplied illustrative inputs. Physical response accuracy is NOT_EVALUATED because measured motions, qualified response amplitudes and approved operating criteria are absent [B].</p>
<ul><li>Component screening is available.<ul><li>The wrapper applies a separate response amplitude curve and criterion to each component and reports the least operable component [C].</li></ul></li>
<li>Numerical evidence is limited to the implemented model.<ul><li>Existing tests check unity and zero response, squared-amplitude scaling, flat-spectrum integration, known amplitude and Rayleigh values, probability rejection and operability behavior [F]. The workflow integration test compares its significant amplitude with a recomputation through the same library [G]; this is a wiring check, not independent physical validation.</li></ul></li></ul>
<h2 id="s7">7. Limitations and Not Covered</h2>
<p>The applicability limits are governed by the supplied response data and linear spectral assumptions [B–E]. Geometry, displacement, heading, speed and measured motion are absent; resistance, effective power, mesh quality and model-to-full-scale scaling are NOT_EVALUATED because this workflow performs no computational fluid dynamics or hull-scale transformation.</p>
<p>Input frequencies may be nonuniform. The response is integrated on the union of the spectrum grid and the input frequencies, with linear interpolation of the response amplitude between supplied samples; the present example uses a uniform grid [A, C–E].</p>
<p>Finite-band normalization and coarse sampling leave resonance and spectral-tail uncertainty unquantified [E]. The result is not a convergence study. Directional spreading, encounter-frequency transformation, coupled response phase, nonlinear roll, slamming, green water, acceleration limits and motion time histories are not calculated by this workflow [C, D].</p>
<p>Not covered: other naval-architecture utilities, response amplitude generation and the lower-level Rayleigh exceedance function. The wrapper screens joint operability by sea state: a sea state counts only when the significant amplitude of every component meets its criterion in that state. It does not calculate the instantaneous joint exceedance probability, that is, the chance that two or more components exceed their limits at the same moment within a sea state, which would need the coupled response phase.</p>
<h2 id="s8">8. Recommendations</h2>
<p>The next engineering assessment is defined by the illustrative screening and the missing physical basis. The following actions follow the input requirements and calculation limitations [B–E].</p>
<p>For any component below its required operability, retain the failing sea states and establish an operating exclusion until qualified response data and approved criteria are supplied. For the illustrative roll resonance, assess heading, damping or operational changes using new response amplitudes, then repeat the criterion comparison [B, C]; a mitigation benefit is not established by the present calculation.</p>
<p>Before physical use, supply response amplitudes for the intended loading, speed and heading; confirm rotational units; and reject non-finite inputs. Refine the response frequency grid and extend its band until the selected motion statistic stabilizes against a maintainer-approved tolerance. Obtain a measured or independently published response case and compare motion amplitudes before adopting operating limits. No numerical release tolerance is inferred here.</p>
<h2 id="s9">9. References and Appendices</h2>
<p>The source register and calculation data are retained for inspection. Repository sources define the software behavior; they do not establish external standard compliance.</p>
<h3>9.1. Data register and detailed calculation</h3>
<p>The public illustrative example is the authoritative input for this calculation [A, B]. Readiness is partial for software demonstration and unavailable for physical acceptance. All numeric inputs below are ASSUMED - to be confirmed for physical use. Missing geometry, environmental survey, response qualification and operating-limit approval are required inputs, not numerical zeroes.</p>
<details><summary>Input data and units</summary><pre>{input_json}</pre></details>
<table><thead><tr><th>Component</th><th>Wave height (m)</th><th>Peak period (s)</th><th>Occurrence (%)</th><th>Amplitude</th><th>Criterion</th><th>Unit</th><th>Disposition</th><th>Source</th></tr></thead><tbody>{results}</tbody></table>
<p>Amplitudes and criteria use the unit in each row. Rounded displays are generated from the full returned values; comparisons use unrounded values. The engine treats values within a relative tolerance of 10⁻⁹ as equal for both amplitude and operability.</p>
<h3>9.2. Source locators and quality evidence</h3>
<p>The reference edition is the repository content identified by the following file digests. No licensed publication is reproduced.</p>
<ol type="A"><li>Public illustrative input; all input arrays, coefficients, weights and criteria.</li>
<li>Public example documentation; workflow purpose and illustrative-data limitation.</li>
<li>Workflow router; component iteration, input validation, output structure and overall disposition.</li>
<li>Spectral engine; response transfer, integration, amplitude convention and weighted operability.</li>
<li>Wave spectrum implementation; selected spectrum shape, uniform grid and discrete energy normalization.</li>
<li>Existing spectral unit tests; analytical and behavioral verification cases.</li>
<li>Dedicated report rebuild and numerical comparison tests; independent hand-calculation fixture.</li></ol>
<ol>{provenance}</ol>
<p>Layout exemplar: docs/api/cfd/turbulent-flat-plate-verification.html. Canonical palette: docs/api/_assets/brand.css. The existing layout and palette are inlined; the document body carries the house-style class.</p>
<p>The callable entry point is <code>digitalmodel.vessel_seakeeping.workflow.router(cfg)</code>. It mutates and returns the configuration and writes detailed and summary comma-separated value files to the configured output directory. The input keys appear in the data register; the returned component summaries and sea-state rows are reproduced above [C]. Rebuild with source imports enabled using <code>python scripts/reports/build_vessel_seakeeping_module_report.py --scratch ../report-calculation</code>; NumPy, SciPy and PyYAML are required. The scratch directory must be outside the checkout.</p>
<p>Quality pre-flight: the rebuild test compares the complete delivered page with a fresh calculation, checks every embedded input and returned result against an independent router call, and verifies the visible result rows. The mutation test confirms that a changed computed amplitude changes the display. These checks establish reproducibility, not physical accuracy. Execution counts and outcomes are recorded with the delivery record.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{html.escape(CHANGES[-1]["change"])}</p></details>
<h2 id="s10">10. Acronyms and Review Notes</h2>
<p>The terminology is defined for interpretation of the screening result. A degree of freedom is an independent translation or rotation; a response amplitude operator is a motion-to-wave amplitude ratio; computational fluid dynamics is a numerical flow-field calculation and is not performed here.</p>
<label for="notes">Review notes</label><textarea id="notes" rows="6" style="width:100%" placeholder="Enter engineering comments"></textarea>
<button id="save-notes" type="button">Save comments beside report</button><p id="save-status" aria-live="polite">Comments are not saved until a file is written. Select the report folder when saving; browsers without a file picker download a comments file for manual placement beside the report.</p>
</main><script id="calculation" type="application/json">{payload}</script>
<script id="changes" type="application/json">{changes}</script><script>{JAVASCRIPT}</script></body></html>
'''
    return '\n'.join(line.rstrip() for line in page.splitlines()) + '\n'


JAVASCRIPT = r'''
const calculation = JSON.parse(document.getElementById('calculation').textContent);
const select = document.getElementById('component');
calculation.summary.forEach((row, index) => {
  const option = document.createElement('option');
  option.textContent = `${index + 1}. ${row.dof} (${row.criterion} ${row.unit})`;
  option.value = String(index);
  select.append(option);
});
function drawChart() {
  const svg = document.getElementById('response-chart'); svg.replaceChildren();
  // validate_output checks one ordered block of sea states per component.
  const count = calculation.inputs.sea_states.length;
  const start = select.selectedIndex * count;
  const rows = calculation.rows.slice(start, start + count);
  const totalWeight = rows.reduce((sum, row) => sum + row.probability, 0);
  const limit = rows[0].criterion, unit = rows[0].unit;
  const xmax = Math.max(...rows.map(row => row.hs)) * 1.1;
  const ymax = Math.max(limit, ...rows.map(row => row.significant_amplitude)) * 1.2;
  const x = value => 80 + value / xmax * 630, y = value => 270 - value / ymax * 220;
  function element(tag, attrs, text) {
    const node = document.createElementNS('http://www.w3.org/2000/svg', tag);
    Object.entries(attrs).forEach(([key, value]) => node.setAttribute(key, value));
    if (text !== undefined) node.textContent = text;
    svg.append(node); return node;
  }
  element('path', {d:'M80 45 V270 H720', fill:'none', stroke:'currentColor'});
  element('text', {x:80,y:25}, `Significant amplitude (${unit})`);
  element('text', {x:300,y:320}, 'Significant wave height (m)');
  element('path', {d:`M80 ${y(limit)} H720`, stroke:'currentColor','stroke-dasharray':'6 4'});
  element('text', {x:85,y:y(limit)-8}, `Criterion ${limit.toFixed(3)} ${unit}`);
  rows.forEach(row => {
    element('text',{x:x(row.hs)-8,y:290},row.hs.toFixed(1));
    const point = element('circle',{cx:x(row.hs),cy:y(row.significant_amplitude),r:7,
      fill:'var(--brand)',tabindex:0});
    const title = document.createElementNS('http://www.w3.org/2000/svg','title');
    title.textContent = `Case: wave height ${row.hs.toFixed(1)} m; period ${row.tp.toFixed(1)} s; ` +
      `occurrence ${(row.probability / totalWeight * 100).toFixed(1)} %; component ${row.dof}; ` +
      `demand ${row.significant_amplitude.toFixed(3)} ${unit}; limit ${limit.toFixed(3)} ${unit}`;
    point.append(title); point.setAttribute('aria-label',title.textContent);
    element('text',{x:x(row.hs)+10,y:y(row.significant_amplitude)},row.significant_amplitude.toFixed(3));
  });
}
select.addEventListener('change',drawChart); drawChart();
document.getElementById('save-notes').addEventListener('click',async () => {
  const text = JSON.stringify({document:'Vessel seakeeping module analysis', revision:'B',
    comments:document.getElementById('notes').value},null,2);
  const status = document.getElementById('save-status');
  try {
    if (window.showSaveFilePicker) {
      const handle = await window.showSaveFilePicker({suggestedName:'comments.json',
        types:[{description:'JSON comments',accept:{'application/json':['.json']}}]});
      const writable = await handle.createWritable(); await writable.write(text); await writable.close();
      status.textContent = 'Comments were saved to the selected file.';
    } else {
      const url = URL.createObjectURL(new Blob([text],{type:'application/json'}));
      const link = document.createElement('a'); link.href=url; link.download='comments.json'; link.click();
      setTimeout(() => URL.revokeObjectURL(url),1000);
      status.textContent = 'A comments download was requested. Place the file beside the report and confirm it is present.';
    }
  } catch (error) { status.textContent = 'Comments were not saved. Retry and select a writable file.'; }
});
'''


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--scratch", type=Path, required=True)
    parser.add_argument("--output-dir", type=Path, default=DESTINATION)
    args = parser.parse_args()
    page = render(args.scratch)
    args.output_dir.mkdir(parents=True, exist_ok=True)
    outputs = {
        "index.html": page,
        "changes.json": json.dumps(CHANGES, indent=2) + "\n",
    }
    for name, text in outputs.items():
        (args.output_dir / name).write_text(text, encoding="utf-8", newline="\n")
    manifest = {
        "schema_version": 1,
        "digest_convention": "SHA-256 over exact committed UTF-8 bytes with LF line endings.",
        "generator": Path(__file__).relative_to(ROOT).as_posix(),
        "generator_sha256": hashlib.sha256(Path(__file__).read_bytes()).hexdigest(),
        "sources": {path: hashlib.sha256((ROOT / path).read_bytes()).hexdigest()
                    for path in SOURCES},
        "artifacts": {name: hashlib.sha256((args.output_dir / name).read_bytes()).hexdigest()
                      for name in outputs},
    }
    (args.output_dir / "manifest.json").write_text(
        json.dumps(manifest, indent=2) + "\n", encoding="utf-8", newline="\n",
    )


if __name__ == "__main__":
    main()
