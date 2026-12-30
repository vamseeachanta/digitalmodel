# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the vessel_db module report, core mass-properties path (#7862)."""

import argparse
import ast
import hashlib
import html
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/marine_ops/vessel_db"
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report for the diffraction mass-properties path "
        "(gyradii.py, mass_properties.py): code review, hand-calculated worked "
        "example and a beam sweep. With no LBP the pitch and yaw radii came "
        "from LOA but the provenance said length_bp; it now says loa. The "
        "OrcaWave body block raised KeyError for a record with a radius gap; "
        "it now raises ValueError naming the gap. An infinite beam or length "
        "gave an infinite radius and NaN was dropped silently; both now raise "
        "ValueError."
    ),
}, {
    "revision": "B", "date": "2026-12-27",
    "change": "Reject impossible tensors at export, preserve independent input changes and non-ship warnings, and correct the inertia rounding bound.",
}]
SOURCES = [
    f"{PACKAGE}/{name}" for name in ("__init__.py", "gyradii.py", "mass_properties.py", "loader.py")
] + [
    "scripts/reports/build_vessel_db_module_report.py",
    "tests/reporting/test_vessel_db_module_report.py",
    "tests/marine_ops/vessel_db/test_vessel_db_review.py",
    "tests/marine_ops/vessel_db/test_gyradii.py",
    "tests/marine_ops/vessel_db/test_mass_properties.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
# Core path covered by this report; the rest of __all__ is listed as follow-up.
INVENTORY = {
    "GyradiiEstimate": ("-", "Radius [m], basis string and optional caveat; as_field() returns the basis."),
    "estimate_gyradii": (
        "Beam [m], length between perpendiculars [m], vessel type.",
        "kxx = 0.35 B, kyy = 0.25 L, kzz = 0.26 L [m], each rounded to 3 decimals, with a caveat for semisubmersible and spar forms.",
    ),
    "MassProperties": (
        "Mass [te], centre of mass [m], radii [m], inertia [te·m²], provenance, gaps.",
        "The diagonal inertia block requires complete moments satisfying the triangle inequalities.",
    ),
    "from_record": (
        "A vessel_db particulars Record.",
        "MassProperties with I = m k² per axis [te·m²], or None without a positive displacement.",
    ),
}
FOLLOW_UP = (
    "loader (Record, datasets, iter_records, load_dataset, load_crane_curves, installation_vessels, "
    "normalize_vessel_name, parse_value, validate_provenance, ProvenanceViolation, vessels_dir); "
    "confidence (ConfidenceTier, RecordConfidence, CapabilityScore, field_confidence, record_confidence, "
    "capability_score); audit (AuditReport, Conflict, audit_cross_source_conflicts, build_audit_report, "
    "run_audit); wed_adapter (construction_crane_vessels, construction_vessels, drilling_rigs, "
    "fleet_summary, resolve_wed_curated_dir); hulls_adapter (library_summary, parse_heading_block_rao, "
    "read_rao_workbook, real_rao_datasets, resolve_rao_library_dir); promote.py"
)
# [H] synthetic inputs, chosen for clean hand arithmetic; not a real vessel.
INPUTS = {
    "name": "SYNTHETIC monohull", "vessel_type": "barge",
    "displacement_t": 20000.0, "beam_m": 32.0, "lbp_m": 160.0, "loa_m": 170.0,
    "vcg_m": 10.0, "lcg_m": -2.0,
    "cited": {"kxx_roll_m": 12.0, "kyy_pitch_m": 42.0, "kzz_yaw_m": 43.0},
    "sweep_beam_m": [20.0, 30.0, 40.0, 50.0, 60.0],
}


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def record(**fields):
    from digitalmodel.marine_ops.vessel_db.loader import Record

    return Record(name=INPUTS["name"], scope="floating", layer="particulars",
                  vessel_type=fields.pop("vessel_type", INPUTS["vessel_type"]), raw_fields=fields)


def summary(mp):
    """Unrounded API outputs for one record."""
    try:
        mp.orcawave_body_block()
        refusal = None
    except ValueError as exc:
        refusal = str(exc)
    return {
        "body_refusal": refusal,
        "mass_te": mp.mass_te, "cog_m": list(mp.cog_m), "gyradii_m": dict(mp.gyradii_m),
        "inertia_te_m2": dict(mp.inertia_te_m2), "provenance": dict(mp.provenance),
        "gaps": list(mp.gaps),
    }


def calculate():
    """Call the public API on the synthetic inputs."""
    from digitalmodel.marine_ops.vessel_db import estimate_gyradii, from_record

    i = INPUTS
    base = {k: i[k] for k in ("displacement_t", "beam_m", "lbp_m", "vcg_m", "lcg_m")}
    worked = from_record(record(**base))
    cited = from_record(record(**base, **i["cited"]))
    fallback = {**base, "loa_m": i["loa_m"]}
    del fallback["lbp_m"]
    loa_only = from_record(record(**fallback))
    semi = estimate_gyradii(i["beam_m"], i["lbp_m"], "semisubmersible")
    no_beam = from_record(record(**{k: v for k, v in base.items() if k != "beam_m"}))
    result = summary(worked)
    return {
        "inputs": i,
        "worked": result,
        "worked_body_block": None if result["body_refusal"] else worked.orcawave_body_block(),
        "cited": summary(cited),
        "loa_fallback": summary(loa_only),
        "semisubmersible_caveat": semi["kxx_roll"].caveat,
        "no_beam_gaps": list(no_beam.gaps),
        "no_beam_body_block_refusal": summary(no_beam)["body_refusal"],
        "beam_sweep": [summary(from_record(record(**{**base, "beam_m": b})))
                       for b in i["sweep_beam_m"]],
    }


def inventory_rows():
    """Bind the inventory to the package's declared public names."""
    tree = ast.parse((ROOT / PACKAGE / "__init__.py").read_text(encoding="utf-8"))
    names = []
    for node in tree.body:
        if isinstance(node, ast.Assign) and any(
                isinstance(t, ast.Name) and t.id == "__all__" for t in node.targets):
            names = [e.value for e in node.value.elts]
    missing = set(INVENTORY) - set(names)
    if missing:
        raise ValueError(f"Core inventory names missing from __all__: {sorted(missing)}")
    return "".join(
        f"<tr><td><code>{html.escape(n)}</code></td><td>{html.escape(INVENTORY[n][0])}</td>"
        f"<td>{html.escape(INVENTORY[n][1])} [S]</td></tr>" for n in INVENTORY)


def render(data):
    """Render a self-contained report in the existing house typography."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    i, w, c, lf = data["inputs"], data["worked"], data["cited"], data["loa_fallback"]
    g, inr = w["gyradii_m"], w["inertia_te_m2"]
    history = "".join(
        f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
        for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)

    def axis_rows(s):
        return "".join(
            f"<tr><td>{ax}</td><td>{s['gyradii_m'][k]:.3f}</td><td>{s['inertia_te_m2'][n]:.1f}</td>"
            f"<td><code>{esc(s['provenance'][n])}</code></td></tr>"
            for ax, k, n in (("Roll", "kxx", "Ixx"), ("Pitch", "kyy", "Iyy"), ("Yaw", "kzz", "Izz")))
    axis_head = ("<thead><tr><th>Axis</th><th>k [m]</th><th>I [te·m²]</th>"
                 "<th>Provenance</th></tr></thead>")
    sweep_rows = "".join(
        f"<tr><td>{b:.1f}</td><td>{s['gyradii_m']['kxx']:.3f}</td><td>{s['inertia_te_m2']['Ixx']:.1f}</td>"
        f"<td>{s['inertia_te_m2']['Ixx'] / inr['Ixx']:.4f}</td>"
        f"<td>{'Refused' if s['body_refusal'] else 'Available'}</td></tr>"
        for b, s in zip(i["sweep_beam_m"], data["beam_sweep"]))
    # Figure: Ixx against beam, with the quadratic I = m (0.35 B)^2 drawn through the points.
    bs = i["sweep_beam_m"]
    imax = max(s["inertia_te_m2"]["Ixx"] for s in data["beam_sweep"])

    def xy(b, val):
        return 70 + 560 * (b - bs[0]) / (bs[-1] - bs[0]), 170 - 140 * val / imax
    curve = " ".join(
        f"{xy(b, i['displacement_t'] * (0.35 * b) ** 2)[0]:.1f},{xy(b, i['displacement_t'] * (0.35 * b) ** 2)[1]:.1f}"
        for b in [bs[0] + k * (bs[-1] - bs[0]) / 40 for k in range(41)])
    dots = "".join(
        f'<circle cx="{xy(b, s["inertia_te_m2"]["Ixx"])[0]:.1f}" cy="{xy(b, s["inertia_te_m2"]["Ixx"])[1]:.1f}" r="4" fill="var(--brand)"/>'
        for b, s in zip(bs, data["beam_sweep"]))
    figure = (f'<svg viewBox="0 0 720 210" role="img" aria-label="Roll inertia against beam">'
              f'<polyline points="{curve}" fill="none" stroke="currentColor" stroke-dasharray="4 3"/>{dots}'
              f'<line x1="70" y1="170" x2="630" y2="170" stroke="currentColor"/>'
              f'<line x1="70" y1="30" x2="70" y2="170" stroke="currentColor"/>'
              f'<text x="60" y="195">B = {bs[0]:.0f} m</text><text x="580" y="195">B = {bs[-1]:.0f} m</text>'
              f'<text x="75" y="25">Ixx = {imax / 1e6:.2f} × 10⁶ te·m²</text></svg>')
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Vessel database module report: mass properties</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }} svg {{ max-width: 100%; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Vessel database module report: mass properties</h1>
<p>Radii of gyration and rigid-body inertia for a diffraction setup from a vessel record; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For the synthetic monohull record of displacement {i['displacement_t']:.0f} te, beam {i['beam_m']:.1f} m and LBP {i['lbp_m']:.1f} m with no cited radii, the public API estimates kxx = {g['kxx']:.3f} m, kyy = {g['kyy']:.3f} m and kzz = {g['kzz']:.3f} m, and gives Ixx = {inr['Ixx']:.1f} te·m², Iyy = {inr['Iyy']:.1f} te·m² and Izz = {inr['Izz']:.1f} te·m² about the centre of mass [H, S]. <b>Export refused.</b> Izz exceeds Ixx + Iyy by {inr['Izz'] - inr['Ixx'] - inr['Iyy']:.0f} te·m². For any physical mass distribution Ixx + Iyy − Izz = 2∫z² dm ≥ 0, and likewise for the other axes [H]. Cited radii replace the estimates and are tagged <code>cited</code> [S].</p>
<p>The review found three defects, now fixed: a record with no LBP used LOA but recorded <code>length_bp</code> in the provenance (F1); the OrcaWave body block raised KeyError when a radius was missing (F2); an infinite beam or length produced an infinite radius and NaN was dropped silently (F3). Four findings stay open in section 8. The source of the three default coefficients is not established: the module names DNV-RP-H103 and Lloyd's guidance without an edition or clause (F4). This report covers <code>gyradii.py</code> and <code>mass_properties.py</code> only; the rest of the package is listed as follow-up in section 9.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> loads curated vessel data and feeds two consumers: installation go/no-go and diffraction setup [S]. A diffraction run needs mass, centre of mass and the inertia tensor of each body. Radii of gyration are rarely published, so <code>estimate_gyradii</code> gives documented ship-form estimates and <code>from_record</code> combines them with the record's displacement and centre of gravity [S]. <code>hydrodynamics/diffraction/vessel_deck_builder.py</code> reads these results [S]. Scope: the four public names of the two core files, one worked example, a cited-radii case, the LOA fallback, a semisubmersible caveat, a radius-gap refusal and a beam sweep.</p>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are synthetic and chosen for clean hand arithmetic [H]. They are not a real vessel.</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Displacement (mass)</td><td>{i['displacement_t']:.0f}</td><td>te</td><td>[H]</td></tr>
<tr><td>Beam B</td><td>{i['beam_m']:.1f}</td><td>m</td><td>[H]</td></tr>
<tr><td>Length between perpendiculars L</td><td>{i['lbp_m']:.1f}</td><td>m</td><td>[H]</td></tr>
<tr><td>Length overall (fallback case only)</td><td>{i['loa_m']:.1f}</td><td>m</td><td>[H]</td></tr>
<tr><td>VCG; LCG</td><td>{i['vcg_m']:.1f}; {i['lcg_m']:.1f}</td><td>m</td><td>[H]; LCG from amidships, forward positive</td></tr>
<tr><td>Cited radii kxx, kyy, kzz (cited case)</td><td>{i['cited']['kxx_roll_m']:.1f}, {i['cited']['kyy_pitch_m']:.1f}, {i['cited']['kzz_yaw_m']:.1f}</td><td>m</td><td>[H]</td></tr>
<tr><td>kxx / B; kyy / L; kzz / L</td><td>0.35; 0.25; 0.26</td><td>-</td><td>[S] module constants; source not established (F4)</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>Ship-form estimates: kxx = 0.35 B, kyy = 0.25 L and kzz = 0.26 L, each rounded to 3 decimals [S]. L is the LBP, or the LOA when the record has no LBP; the provenance names which one (F1). For semisubmersible and spar types the same relations are applied with a caveat, because column spacing or draft governs those radii [S]. A cited radius in the record replaces the estimate. The mass moment of inertia about the centre of mass is I = m k² per axis, with m the displacement in tonnes [S]. The tensor is diagonal: principal axes are assumed, since products of inertia need a weight breakdown [S]. Centre of mass: cited LCG, TCG and VCG; otherwise amidships, the centreline and the keel datum, each tagged <code>default</code>, with <code>vcg</code> listed as a gap [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Public names covered by this report (all in the package <code>__all__</code>).</p>
<h2 id="s5">5. Worked example</h2>
<p>kxx = 0.35 × 32 = 11.200 m; kyy = 0.25 × 160 = 40.000 m; kzz = 0.26 × 160 = 41.600 m. Ixx = 20000 × 11.2² = 20000 × 125.44 = 2 508 800 te·m². Iyy = 20000 × 40² = 32 000 000 te·m². Izz = 20000 × 41.6² = 20000 × 1730.56 = 34 611 200 te·m². Centre of mass (−2.0, 0.0, 10.0) m from the cited LCG and VCG; TCG defaults to the centreline [H].</p>
<p>Cited case: Ixx = 20000 × 12² = 2 880 000, Iyy = 20000 × 42² = 35 280 000 and Izz = 20000 × 43² = 36 980 000 te·m² [H]. LOA fallback: kyy = 0.25 × 170 = 42.500 m and kzz = 0.26 × 170 = 44.200 m, recorded as <code>{esc(lf['provenance']['Iyy'])}</code> [H, S].</p>
<table>{axis_head}<tbody>{axis_rows(w)}</tbody></table>
<p class="caption">Table 4. Estimated radii. Export refused. {esc(w['body_refusal'])}.</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/reporting/test_vessel_db_module_report.py</code> repeats the hand arithmetic on the committed <a href="results.json">results.json</a> and on a fresh API call, shows that a 0.1 % error in one inertia fails the oracle, rebuilds the report byte for byte and checks the manifest digests. <code>tests/marine_ops/vessel_db/test_vessel_db_review.py</code> pins fixes F1 to F3; <code>test_gyradii.py</code> and <code>test_mass_properties.py</code> pin the existing behaviour [T]. The comparator is closed-form hand arithmetic of the same relations. No measured radius of gyration or inclining-test result is compared, so the accuracy of the 0.35 / 0.25 / 0.26 estimates for any real hull is not established.</p>
<h2 id="s7">7. Results</h2>
<table>{axis_head}<tbody>{axis_rows(c)}</tbody></table>
<p class="caption">Table 5. Cited-radii case: each axis tagged <code>cited</code>.</p>
<table>{axis_head}<tbody>{axis_rows(lf)}</tbody></table>
<p class="caption">Table 6. LOA fallback with centre of mass {lf['cog_m']} m. Export refused. {esc(lf['body_refusal'])}.</p>
<table><thead><tr><th>Beam [m]</th><th>kxx [m]</th><th>Ixx [te·m²]</th><th>Ixx / Ixx(32 m) [-]</th><th>Body export</th></tr></thead><tbody>{sweep_rows}</tbody></table>
<p class="caption">Table 7. Beam sweep at {i['displacement_t']:.0f} te and L = {i['lbp_m']:.1f} m; Ixx scales with B².</p>
<figure>{figure}<figcaption>Figure 1. Roll inertia Ixx against beam from the public API (points) and m (0.35 B)² (dashed) [H, S].</figcaption></figure>
<p>The cited radii allow export. A record with no beam has the gap {esc(', '.join(data['no_beam_gaps']))}; its block is refused: <code>{esc(data['no_beam_body_block_refusal'] or 'not refused')}</code> [S, T]. Semisubmersible caveat: <q>{esc(data['semisubmersible_caveat'])}</q> [S].</p>
<p>Displayed values are rounded; <a href="results.json">results.json</a> keeps unrounded API outputs.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> With no LBP, <code>from_record</code> took L from the LOA but the basis read <code>estimated:kyy=0.25*length_bp</code>. LOA exceeds LBP, so the radius is larger than the relation states; the basis now reads <code>estimated:kyy=0.25*loa</code> [S, T].</li>
<li><b>F2, fixed.</b> <code>orcawave_body_block()</code> raised KeyError for a record with a radius gap (for example no beam). It now raises ValueError and names the missing radius [S, T].</li>
<li><b>F3, fixed.</b> An infinite beam or length gave an infinite radius and inertia; NaN was dropped without notice. Both now raise ValueError. Zero and negative values still count as not available, as the existing tests pin [S, T].</li>
<li><b>F4, open.</b> The coefficients 0.35 B, 0.25 L and 0.26 L and their quoted ranges cite "DNV-RP-H103 / Lloyd's guidance" with no edition, clause or table. The source is not established; a locator is needed before the defaults can be called sourced.</li>
<li><b>F5, open.</b> When VCG is absent the body block carries z = 0.0 (keel datum) as a number. The gap is in <code>gaps</code> and the provenance, and <code>vessel_deck_builder</code> adds a note, but the block itself does not refuse [S].</li>
<li><b>F6, open.</b> Radii are rounded to 3 decimals before I = m k². For unrounded radius k and rounding limit δ = 0.0005 m, the relative error in I is bounded by 2δ/k + (δ/k)², at most 0.0001000025 for k ≥ 10 m [H].</li>
<li><b>F7, open.</b> The block assumes OrcaWave mass in te and inertia in te·m² about the centre of mass. These units against the current OrcaWave documentation are not established here; no licensed run was made.</li>
<li>NOT_EVALUATED: products of inertia, radii for semisubmersible and spar forms, added mass, free-surface and liquid-cargo effects, loading conditions other than the record's displacement, and accuracy against measured radii.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>F4 needs a clause or table locator for each coefficient, or a replacement source; until then the defaults should be treated as unsourced screening values. F5 should be decided with the diffraction owners: refuse the block without VCG, or keep the note. Follow-up reports are recommended for the rest of the package: {esc(FOLLOW_UP)}.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the arithmetic in sections 4 and 5.</li>
<li>[S] Module source; digests below.</li>
<li>[T] The test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# Vessel database module report: mass properties

The [module report](index.html) reviews the diffraction mass-properties path of
`src/digitalmodel/marine_ops/vessel_db` (`gyradii.py`, `mass_properties.py`).
It works one synthetic monohull by hand, with cited radii, the LOA fallback and
a beam sweep. It records three fixed defects (LOA fallback mislabelled, KeyError
on a radius gap, non-finite dimensions accepted) and four open findings,
including the unestablished source of the default coefficients.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_vessel_db_module_report.py --output-dir docs/reports/modules/vessel_db
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_vessel_db_module_report.py` checks the hand calculation
against `results.json`, a byte-identical rebuild and the manifest.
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
