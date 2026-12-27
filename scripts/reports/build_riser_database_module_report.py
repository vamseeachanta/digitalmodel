# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the riser_database module report (#7854)."""

import argparse
import ast
from collections import Counter
import hashlib
import html
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/riser_database"
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report of the core sub-package (loader, citation getters, "
        "code-check getter): code review, database load and join worked by hand, "
        "factor arithmetic. A malformed manifest table entry (digest missing or not "
        "64 hex characters, entry not a mapping, table list not a mapping) now "
        "raises RiserDatabaseError; it had escaped as KeyError or TypeError, against "
        "the loader's fail-closed contract. A boolean override of the DNV safety "
        "class factor is now refused; True had returned 1.0."
    ),
}]
SOURCES = [
    f"{PACKAGE}/{name}" for name in (
        "__init__.py", "loader.py", "getters.py", "code_check_getters.py",
    )
] + [
    "data/riser_database/manifest.yaml",
    "scripts/reports/build_riser_database_module_report.py",
    "tests/reporting/test_riser_database_module_report.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "DEFAULT_DB_ROOT": ("-", "Path of the public tables, data/riser_database."),
    "AmjigEnvelopeCriteria": ("-", "Record of three cited AMJIG criteria for one mode."),
    "MaterialSnScfDffRow": ("-", "Row: S-N curve reference, SCF and DFF getter names, code id."),
    "RiserConfigRow": ("-", "Row: configuration id, riser type, source path, depth [m], OD and wall [mm]."),
    "RiserDatabase": ("Database root path.", "Fail-closed in-memory view of five tables; unknown keys raise."),
    "RiserDatabaseError": ("Table name; reason.", "Loader and lookup error."),
    "RigRiserInterfaceRow": ("-", "Row: rig-class tensioner, stroke and moonpool data [kips, ft]."),
    "RiserStackupRow": ("-", "Row: stack-up handle, topology class, depth band, rig reference."),
    "StandardsCrosswalkRow": ("-", "Row: code id, clause identifier and wiki path; no values."),
    "get_amjig_envelope_criteria": ("Operating mode; wiki root.", "Cited criteria read from the private wiki page."),
    "get_buoyancy_tension_factor": ("Optional override in (0, 1]; wiki root.", "Cited f_bt [-]."),
    "get_dnv_safety_class_factor": ("Safety class; optional override > 0; wiki root.", "Cited gamma_SC [-]."),
    "get_flexjoint_angle_limit": ("'mean' or 'max'; optional override (0, 90]; wiki root.", "Cited angle [deg]."),
    "get_riser_dff": ("Optional safety class; optional override > 0; wiki root.", "Cited DFF [-]."),
    "get_riser_scf": ("Optional override > 0; wiki root.", "Cited SCF [-]."),
    "get_tension_weight_factor": ("Optional override > 0; wiki root.", "Cited f_wt [-]."),
    "get_von_mises_design_factor": ("Optional override in (0, 1]; wiki root.", "Cited design factor [-]."),
    "riser_citations": ("Optional wiki root.", "Five cited factors, or {} in standalone mode."),
}
# [H] synthetic, chosen for clean arithmetic; not a material grade or design case.
INPUTS = {"smys_mpa": 450.0, "fatigue_damage_per_year": 0.003, "design_life_years": 25.0}


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026").replace("<", "\\u003c").replace(">", "\\u003e")


def calculate():
    """Load the public tables and evaluate the factor arithmetic from module constants."""
    from digitalmodel.riser_database import RiserDatabase, code_check_getters as cc, getters as g

    db = RiserDatabase.load()
    rig_refs = {r.rig_ref for r in db.rigs}
    linked = [s for s in db.stackups if s.rig_ref]
    i = INPUTS
    damage = i["fatigue_damage_per_year"] * i["design_life_years"]
    dff = dict(g.RISER_DFF_BY_SAFETY_CLASS)
    return {
        "inputs": i,
        "row_counts": {"config_catalog": len(db.configs), "standards_crosswalk": len(db.crosswalk_rows),
                       "material_sn_scf_dff": len(db.materials), "riser_stackup": len(db.stackups),
                       "rig_riser_interface": len(db.rigs)},
        "config_riser_types": dict(sorted(Counter(c.riser_type for c in db.configs).items())),
        "stackups_with_rig_ref": len(linked),
        "stackups_rig_ref_resolved": sum(1 for s in linked if s.rig_ref in rig_refs),
        "capacity_basis": dict(sorted(Counter(r.tensioner_capacity_basis or "(none held)"
                                              for r in db.rigs).items())),
        "crosswalk_code_ids": sorted(r.code_id for r in db.crosswalk_rows),
        "dff_by_class": dff,
        "allowable_damage_by_class": {k: 1.0 / v for k, v in dff.items()},
        "life_damage": damage,
        "life_damage_ratio_by_class": {k: damage * v for k, v in dff.items()},
        "gamma_sc_by_class": dict(cc._SAFETY_CLASS_FACTORS),
        "von_mises_design_factor": g.RISER_VON_MISES_DESIGN_FACTOR,
        "von_mises_allowable_mpa": g.RISER_VON_MISES_DESIGN_FACTOR * i["smys_mpa"],
        "von_mises_allowable_two_thirds_mpa": 2.0 / 3.0 * i["smys_mpa"],
        "f_wt": g.RISER_F_WT_DEFAULT, "f_bt": g.RISER_F_BT_DEFAULT, "scf": g.RISER_SCF_DEFAULT,
        "flexjoint_mean_deg": g.RISER_FLEXJOINT_ANGLE_MEAN_DEG,
        "flexjoint_max_deg": g.RISER_FLEXJOINT_ANGLE_MAX_DEG,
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
    """Render a self-contained report in the existing house typography."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    i, n = data["inputs"], data["row_counts"]
    history = "".join(f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
                      for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    count_rows = "".join(f"<tr><td><code>{esc(t)}</code></td><td>{c}</td></tr>" for t, c in n.items())
    type_rows = "".join(f"<tr><td>{esc(t)}</td><td>{c}</td></tr>" for t, c in data["config_riser_types"].items())
    basis_rows = "".join(f"<tr><td>{esc(t)}</td><td>{c}</td></tr>" for t, c in data["capacity_basis"].items())
    factor_rows = "".join(
        f"<tr><td>{esc(k.capitalize())}</td><td>{data['dff_by_class'][k]:.1f}</td>"
        f"<td>{data['allowable_damage_by_class'][k]:.4f}</td><td>{data['life_damage_ratio_by_class'][k]:.3f}</td>"
        f"<td>{'within' if data['life_damage_ratio_by_class'][k] <= 1 else 'exceeds'}</td>"
        f"<td>{data['gamma_sc_by_class'][k]:.2f}</td></tr>" for k in ("low", "normal", "high"))
    vm = data["von_mises_allowable_mpa"]
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Riser database module report</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Riser database module report</h1>
<p>Public riser reference tables, their fail-closed loader and the cited riser design-factor getters; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>The public riser database loads five tables with {sum(n.values())} rows in all, and each row count equals the count read independently from the CSV files and the manifest [S, T]. Of the {n['riser_stackup']} stack-up handles, {data['stackups_with_rig_ref']} name a rig class and all {data['stackups_rig_ref_resolved']} resolve to a row of the rig interface table [S, T]. The factor arithmetic from the module constants gives an allowable fatigue damage of 1/DFF = {data['allowable_damage_by_class']['high']:.4f} for the High safety class, and a von Mises allowable of {vm:.1f} MPa for a synthetic SMYS of {i['smys_mpa']:.0f} MPa with the design factor {data['von_mises_design_factor']} [H, S].</p>
<p>The code review found two defects, now fixed. A malformed manifest table entry escaped as KeyError or TypeError instead of the loader's RiserDatabaseError (F1), and the DNV safety class factor accepted a boolean override, returning 1.0 for True (F2). Four findings remain open in section 8. The design factor 0.67 is 0.5 % above the 2/3 that the getter docstring names (F4). The package holds identifiers and well-known scalar factors only; licensed table values resolve through the private wiki and are not evaluated in this report.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> holds the riser domain database: five public reference tables under <code>data/riser_database/</code>, a loader that checks each file against a SHA-256 and row count in the manifest, and getters that return riser design factors as cited values whose citation identity is checked against a standards wiki page [S]. This report covers the core sub-package: <code>loader.py</code>, <code>getters.py</code>, <code>code_check_getters.py</code> and the names in <code>__all__</code>. The case catalogues and bridges in the same folder (flexible riser, SLWR, hybrid riser tower, flexible jumper, drilling riser stack-up, landing string and rig-interface modules) are outside this report and are listed for follow-up reports.</p>
<h2 id="s3">3. Input basis</h2>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Synthetic SMYS for the von Mises allowable</td><td>{i['smys_mpa']:.0f}</td><td>MPa</td><td>[H]; not a material grade</td></tr>
<tr><td>Synthetic annual fatigue damage</td><td>{i['fatigue_damage_per_year']}</td><td>1/year</td><td>[H]</td></tr>
<tr><td>Synthetic design life</td><td>{i['design_life_years']:.0f}</td><td>years</td><td>[H]</td></tr>
<tr><td>DFF Low, Normal, High</td><td>3.0, 6.0, 10.0</td><td>-</td><td>[S] <code>RISER_DFF_BY_SAFETY_CLASS</code>; cited to DNV-OS-F201 (2010) Sec.5</td></tr>
<tr><td>gamma_SC Low, Normal, High</td><td>1.04, 1.14, 1.26</td><td>-</td><td>[S] legacy code-check defaults; cited to DNV-OS-F201 (2010) Sec.5</td></tr>
<tr><td>Von Mises design factor</td><td>{data['von_mises_design_factor']}</td><td>-</td><td>[S]; cited to API STD 2RD (2013) Sec.5</td></tr>
<tr><td>f_wt; f_bt</td><td>{data['f_wt']}; {data['f_bt']}</td><td>-</td><td>[S]; cited to API RP 16Q (1993) Sec.3.3</td></tr>
<tr><td>Flex-joint mean; max angle</td><td>{data['flexjoint_mean_deg']}; {data['flexjoint_max_deg']}</td><td>deg</td><td>[S]; cited to API RP 16Q (1993), no clause number held (F6)</td></tr>
<tr><td>SCF default</td><td>{data['scf']}</td><td>-</td><td>[S]; neutral default, methodology cited to DNV-RP-C203</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources. The factor values were not checked against the standards in this report; section 8 states the status.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>The loader reads <code>manifest.yaml</code> with a YAML loader that refuses repeated keys, requires exactly the five known tables, reads each CSV with a 5 MiB cap, compares its SHA-256 and row count with the manifest, checks the column order against the row type, parses numeric cells as plain finite decimals and refuses duplicate keys. Any failure raises <code>RiserDatabaseError</code> and nothing is loaded. A lookup of an unknown key raises; there is no default or fuzzy match [S].</p>
<p>Each getter builds a citation (code id, publisher, revision, section, wiki path), validates it against the wiki page fail-closed and returns the value with its units. An override replaces the value and the note records the default. For SCF, 1.0 is the neutral module default and DNV-RP-C203 supplies the methodology only. <code>riser_citations</code> returns an empty mapping with a one-time warning only when no wiki can be found at all [S].</p>
<p>Factor arithmetic used here: allowable damage D<sub>allow</sub> = 1/DFF; life damage ratio = D<sub>life</sub> · DFF, at most 1 to pass; von Mises allowable &sigma;<sub>allow</sub> = DF · SMYS [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Public names of the package (<code>__all__</code>).</p>
<h2 id="s5">5. Worked example</h2>
<p>Database: the manifest declares 42, 5, 3, 84 and 10 rows; a plain count of data lines in each CSV gives the same, {sum(n.values())} in all. In <code>riser_stackup.csv</code>, {data['stackups_with_rig_ref']} rows carry a non-empty <code>rig_ref</code>, and each matches one <code>rig_ref</code> of <code>rig_riser_interface.csv</code> [T].</p>
<p>Fatigue: D<sub>life</sub> = {i['fatigue_damage_per_year']} × {i['design_life_years']:.0f} = {data['life_damage']:.3f}. With DFF 3, 6 and 10 the ratio D<sub>life</sub> · DFF is 0.225, 0.450 and 0.750, each at most 1; with the High-class DFF 10 the life damage could rise to 0.100 before the limit [H].</p>
<p>Stress: &sigma;<sub>allow</sub> = 0.67 × 450 = 301.5 MPa. With the exact 2/3 it would be 300.0 MPa; the module value is 1.5 MPa (0.5 %) higher (F4) [H].</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/reporting/test_riser_database_module_report.py</code> counts the CSV rows with the standard <code>csv</code> module, joins the stack-up and rig tables by hand, repeats the factor arithmetic with numbers written out, checks the committed <a href="results.json">results.json</a> against those values, rebuilds the report byte for byte and checks the manifest digests. The same file holds the F1 and F2 regressions [T]. The comparator class is hand counting and hand arithmetic; the factor values themselves have no independent comparator in this report.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Table</th><th>Rows</th></tr></thead><tbody>{count_rows}</tbody></table>
<p class="caption">Table 4. Rows loaded per table; each equals the manifest count.</p>
<table><thead><tr><th>Riser type</th><th>Configurations</th></tr></thead><tbody>{type_rows}</tbody></table>
<p class="caption">Table 5. Configuration catalogue by riser type.</p>
<table><thead><tr><th>Tensioner capacity basis</th><th>Rig rows</th></tr></thead><tbody>{basis_rows}</tbody></table>
<p class="caption">Table 6. Rig interface rows by capacity basis.</p>
<table><thead><tr><th>Safety class</th><th>DFF [-]</th><th>1/DFF [-]</th><th>D<sub>life</sub> · DFF [-]</th><th>Against 1.0</th><th>gamma_SC [-]</th></tr></thead><tbody>{factor_rows}</tbody></table>
<p class="caption">Table 7. Factor arithmetic by safety class for the synthetic life damage {data['life_damage']:.3f}.</p>
<p>Displayed values are rounded; <a href="results.json">results.json</a> keeps unrounded outputs.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> A manifest table entry without a <code>sha256</code>, with a non-text digest, given as text instead of a mapping, or a <code>tables</code> list instead of a mapping raised KeyError or TypeError. The module docstring promises RiserDatabaseError for a malformed table. The digest must now be 64 lower-case hex characters and each case raises RiserDatabaseError [S, T].</li>
<li><b>F2, fixed.</b> <code>get_dnv_safety_class_factor(override=True)</code> returned gamma_SC = 1.0, because <code>float(True)</code> is 1.0. The other getters refuse booleans. A boolean override now raises ValueError [S, T].</li>
<li><b>F3, open.</b> <code>get_riser_dff</code> trims and lower-cases the safety class and maps "medium" to "normal"; <code>get_dnv_safety_class_factor</code> takes only the exact words. " Normal " gives DFF 6.0 but raises for gamma_SC [S]. One rule for both is recommended.</li>
<li><b>F4, open.</b> <code>RISER_VON_MISES_DESIGN_FACTOR</code> is 0.67 while the getter docstring names the 2/3 operating case; the allowable is 0.5 % higher than 2/3 · SMYS. Whether API STD 2RD states 0.67 or 2/3 is not established here; the standard was not opened in this run [S].</li>
<li><b>F5, open.</b> The gamma_SC values are retained legacy defaults; the module's own note says the factor and clause were not validated against the licensed copy [S].</li>
<li><b>F6, open.</b> The flex-joint angle getter cites API RP 16Q with the section "operating limits (flex-joint angle)" and no clause number [S].</li>
<li>NOT_EVALUATED: citation resolution against the wiki pages (the report build does not read the wiki), the AMJIG criteria values (licensed, wiki only), every factor value against its standard, and the riser case catalogues and bridges named in section 2.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>F3 is a small change with a test. F4 needs the API STD 2RD clause before any value moves, because the factor feeds the operating envelope. F5 and F6 need the standard text in the private wiki. Module reports for the case catalogues should follow, one per catalogue.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the arithmetic in sections 4 and 5.</li>
<li>[S] Module source and the public tables; digests below.</li>
<li>[T] The test file named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# Riser database module report

The [module report](index.html) reviews the core of `src/digitalmodel/riser_database`
(loader, citation getters and code-check getter): it loads the five public tables,
counts and joins them by hand, and works the design-factor arithmetic. It records
two fixed defects (a malformed manifest entry escaped the fail-closed error; a
boolean override was accepted) and four open findings. Factor values are not
checked against the standards.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_riser_database_module_report.py --output-dir docs/reports/modules/riser_database
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_riser_database_module_report.py` checks the hand counts
and arithmetic against `results.json`, a byte-identical rebuild and the manifest.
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
