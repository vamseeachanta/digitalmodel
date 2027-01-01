# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the subsea control-systems module report (#8001)."""

import argparse
import ast
import hashlib
import html
import json
import os
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/subsea/control_systems"
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report: public API inventory, a synthetic two-tree "
        "multiplex topology with dual umbilicals worked by hand (FMEA single "
        "points, signal-loss budget, availability by state enumeration). "
        "reachable_tree_ids now refuses a bare string as a fault set (F1: "
        "disabled_nodes='ab' was read as nodes 'a' and 'b' and silently "
        "disabled both)."
    ),
}]
SOURCES = [
    f"{PACKAGE}/{name}" for name in ("__init__.py", "architecture.py", "reliability.py")
] + [
    "scripts/reports/build_control_systems_module_report.py",
    "tests/reporting/test_control_systems_module_report.py",
    "tests/subsea/control_systems/test_review_8001.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "COMPONENT_CLASSES": ("-", "Tuple host, manifold, scm, tree, link; FMEA classes and sort order."),
    "MAX_UNCERTAIN_COMPONENTS": ("-", "16; cap on components with availability strictly between 0 and 1."),
    "Node": ("Nonblank id; kind host, manifold, scm or tree.", "Validated immutable node."),
    "Link": ("Nonblank id, source and target node ids.", "Validated directed link; parallel links allowed."),
    "ControlTopology": (
        "Nodes, links, host id, control mode (multiplex or direct-hydraulic), architecture (electro-hydraulic or all-electric).",
        "Validated acyclic graph; reachable_tree_ids(disabled_nodes, disabled_links) gives the trees still reached.",
    ),
    "FailureMode": ("Component class, nonblank mode name, loses_connectivity flag.", "Caller-declared failure mode."),
    "FmeaRow": ("-", "Component, class, mode, flag, lost tree ids; single_point property."),
    "propagate_failure_modes": ("Topology and failure modes.", "Sorted FmeaRow tuple; one row per component and mode."),
    "SignalBudget": ("-", "Received level [dB], margin [dB], pass flag, maximum length [km]."),
    "signal_budget": (
        "Launch level [dB], attenuation [dB/km], length [km], fixed loss [dB], receiver threshold [dB], required margin [dB].",
        "SignalBudget.",
    ),
    "AvailabilityResult": ("-", "Per-tree availability, expected trees controlled, all-trees availability, states enumerated."),
    "availability_rollup": (
        "Topology; availability in [0, 1] for every node and every link.",
        "AvailabilityResult by exact enumeration of up and down states.",
    ),
}
# [H] synthetic inputs chosen for clean hand arithmetic; not a field layout or vendor data.
NODES = [("host", "host"), ("manifold", "manifold"), ("scm-1", "scm"), ("scm-2", "scm"),
         ("tree-1", "tree"), ("tree-2", "tree")]
LINKS = [("umb-a", "host", "manifold"), ("umb-b", "host", "manifold"),
         ("ctl-1", "manifold", "scm-1"), ("ctl-2", "manifold", "scm-2"),
         ("well-1", "scm-1", "tree-1"), ("well-2", "scm-2", "tree-2")]
MODES = [("manifold", "external leak", False), ("scm", "module loss", True),
         ("link", "severed", True)]
NODE_AVAILABILITY = {"host": 1.0, "manifold": 1.0, "scm-1": 0.9, "scm-2": 0.9,
                     "tree-1": 1.0, "tree-2": 1.0}
LINK_AVAILABILITY = {"umb-a": 0.8, "umb-b": 0.8, "ctl-1": 1.0, "ctl-2": 1.0,
                     "well-1": 1.0, "well-2": 1.0}
BUDGET = {"launch_level_db": 10.0, "attenuation_db_per_km": 0.5, "length_km": 30.0,
          "fixed_loss_db": 3.0, "receiver_threshold_db": -20.0, "required_margin_db": 6.0}
INPUTS = {"nodes": NODES, "links": LINKS, "modes": MODES, "node_availability": NODE_AVAILABILITY,
          "link_availability": LINK_AVAILABILITY, "signal_budget": BUDGET}


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def topology():
    """The synthetic two-tree multiplex topology with dual umbilicals."""
    from digitalmodel.subsea.control_systems import ControlTopology, Link, Node

    return ControlTopology(
        nodes=tuple(Node(i, k) for i, k in NODES),
        links=tuple(Link(i, s, t) for i, s, t in LINKS),
        host_id="host", control_mode="multiplex", architecture="electro-hydraulic")


def calculate():
    """Call the public API on the synthetic inputs."""
    from digitalmodel.subsea.control_systems import (
        FailureMode, availability_rollup, propagate_failure_modes, signal_budget)

    topo = topology()
    rows = propagate_failure_modes(topo, [FailureMode(*m) for m in MODES])
    budget = signal_budget(**BUDGET)
    avail = availability_rollup(topo, NODE_AVAILABILITY, LINK_AVAILABILITY)
    return {
        "inputs": INPUTS,
        "healthy_trees": list(topo.reachable_tree_ids()),
        "fmea": [{"component_id": r.component_id, "component_class": r.component_class,
                  "mode": r.mode, "loses_connectivity": r.loses_connectivity,
                  "lost_tree_ids": list(r.lost_tree_ids), "single_point": r.single_point}
                 for r in rows],
        "signal_budget": {"received_level_db": budget.received_level_db,
                          "margin_db": budget.margin_db, "passes": budget.passes,
                          "max_length_km": budget.max_length_km},
        "availability": {"tree_availability": dict(avail.tree_availability),
                         "expected_trees_controlled": avail.expected_trees_controlled,
                         "all_trees_availability": avail.all_trees_availability,
                         "enumerated_states": avail.enumerated_states},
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
    sb, av = data["signal_budget"], data["availability"]
    tree_av = av["tree_availability"]
    history = "".join(
        f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
        for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    node_rows = "".join(
        f"<tr><td><code>{esc(i)}</code></td><td>{esc(k)}</td><td>{NODE_AVAILABILITY[i]:.2f}</td><td>[H]</td></tr>"
        for i, k in NODES)
    link_rows = "".join(
        f"<tr><td><code>{esc(i)}</code></td><td>{esc(s)} → {esc(t)}</td><td>{LINK_AVAILABILITY[i]:.2f}</td><td>[H]</td></tr>"
        for i, s, t in LINKS)
    budget_rows = "".join(
        f"<tr><td><code>{esc(k)}</code></td><td>{v:g}</td><td>[H]</td></tr>" for k, v in BUDGET.items())
    fmea_rows = "".join(
        f"<tr><td><code>{esc(r['component_id'])}</code></td><td>{esc(r['component_class'])}</td>"
        f"<td>{esc(r['mode'])}</td><td>{'yes' if r['loses_connectivity'] else 'no'}</td>"
        f"<td>{esc(', '.join(r['lost_tree_ids']) or '-')}</td><td>{'yes' if r['single_point'] else 'no'}</td></tr>"
        for r in data["fmea"])
    singles = sum(r["single_point"] for r in data["fmea"])
    tree_rows = "".join(f"<tr><td><code>{esc(t)}</code></td><td>{a:.6f}</td></tr>" for t, a in tree_av.items())
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Subsea control systems module report</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Subsea control systems module report</h1>
<p>Control topology, FMEA connectivity propagation, signal-loss budget and availability roll-up; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For a synthetic multiplex layout with two parallel umbilicals, one manifold and one subsea control module (SCM) per tree, the module reports {singles} single-point components of {len(data['fmea'])} FMEA rows: both SCMs and the four in-field links. The dual umbilicals are not single points [H, S]. Each tree has an availability of {tree_av['tree-1']:.6f}, the expected number of trees controlled is {av['expected_trees_controlled']:.6f} and both trees are controlled together with probability {av['all_trees_availability']:.6f}, from {av['enumerated_states']} enumerated states [H, S]. A 30 km link at 0.5 dB/km leaves a margin of {sb['margin_db']:.3f} dB over the receiver threshold against a required 6 dB, so the budget passes; the maximum length at that margin is {sb['max_length_km']:.3f} km [H, S]. Each value agrees with the hand arithmetic of section 5 to a relative tolerance of 1e-12 [T].</p>
<p>The code review found one defect, now fixed. <code>reachable_tree_ids</code> iterated a bare string fault set by character, so <code>disabled_nodes="ab"</code> disabled nodes <code>a</code> and <code>b</code> without error (F1). A string is now refused. Five findings stay open (section 8). Connectivity is not physical qualification: hydraulic and electrical feasibility, safety integrity and standards compliance are not established.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> holds a directed acyclic control graph (<code>architecture.py</code>) and three calculations on it (<code>reliability.py</code>) [S]. No failure rates, availabilities, attenuation values, signal levels or thresholds are built in; every value is supplied by the caller [S]. The docstrings in <code>architecture.py</code> and <code>reliability.py</code> state that the API 17F / ISO 13628-6 edition and clause mapping are unverified, and no clause is cited [S]. This report covers every public name, one worked example and the review findings.</p>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are synthetic and chosen for clean hand arithmetic [H]. They are not a field layout, a vendor reliability figure or a modem specification. Control mode is multiplex and architecture electro-hydraulic; both are labels only [S].</p>
<table><thead><tr><th>Node</th><th>Kind</th><th>Availability [-]</th><th>Source</th></tr></thead><tbody>{node_rows}</tbody></table>
<p class="caption">Table 2. Nodes and their availabilities.</p>
<table><thead><tr><th>Link</th><th>Direction</th><th>Availability [-]</th><th>Source</th></tr></thead><tbody>{link_rows}</tbody></table>
<p class="caption">Table 3. Links and their availabilities. umb-a and umb-b are parallel umbilicals.</p>
<table><thead><tr><th>Signal-budget input</th><th>Value (dB, dB/km or km)</th><th>Source</th></tr></thead><tbody>{budget_rows}</tbody></table>
<p class="caption">Table 4. Signal-budget inputs. Levels share one dB reference.</p>
<p>Failure modes declared [H]: manifold external leak (no loss of connectivity), SCM module loss (loss of connectivity), link severed (loss of connectivity).</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>For a mode with <code>loses_connectivity=True</code>, the FMEA disables each component of that class in turn and counts the trees that lose their path from the host. Other modes lose no trees. A row with any lost tree is a single point [S]. Signal budget: received = launch − α L − fixed loss; margin = received − threshold; passes when margin ≥ required margin (1e-9 dB allowance); maximum length = (launch − fixed loss − threshold − required margin) / α, floored at 0 km [S]. Availability: every up and down state of the components with availability strictly between 0 and 1 is enumerated, with independent components; the probability of the states in which a tree is reached is its availability [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 5. Public names of the package (<code>__all__</code>).</p>
<h2 id="s5">5. Worked example</h2>
<p>FMEA. With everything up, both trees are reached. Losing umb-a leaves umb-b, so no tree is lost; likewise umb-b. Losing scm-1, ctl-1 or well-1 cuts the only path to tree-1; scm-2, ctl-2 and well-2 cut tree-2. The manifold leak mode does not remove connectivity, so its row has no lost tree. That gives 9 rows (1 manifold, 2 SCM, 6 link) and 6 single points [H].</p>
<p>Signal budget. Received = 10 − 0.5 × 30 − 3 = −8.000 dB; margin = −8 − (−20) = 12.000 dB ≥ 6 dB, so the budget passes; maximum length = (10 − 3 + 20 − 6) / 0.5 = 42.000 km [H].</p>
<p>Availability. Four components are uncertain (umb-a, umb-b, scm-1, scm-2), so 2<sup>4</sup> = 16 states are enumerated. At least one umbilical is up with probability 1 − 0.2 × 0.2 = 0.96. Each tree also needs its own SCM: 0.96 × 0.9 = 0.864. Expected trees controlled: 2 × 0.864 = 1.728. Both trees together need one umbilical and both SCMs: 0.96 × 0.9 × 0.9 = 0.7776. These follow from the product rule for independent events and the complement rule [H].</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/reporting/test_control_systems_module_report.py</code> checks the committed <a href="results.json">results.json</a> and a fresh API call against the numbers of section 5, shows that a 0.1 % error fails that check, rebuilds the report byte for byte and checks the manifest digests. <code>tests/subsea/control_systems/test_review_8001.py</code> holds the F1 counterexample [T]. The comparator class is closed-form hand calculation; no field reliability data or independent tool comparison exists for this module.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Component</th><th>Class</th><th>Mode</th><th>Loses connectivity</th><th>Lost trees</th><th>Single point</th></tr></thead><tbody>{fmea_rows}</tbody></table>
<p class="caption">Table 6. FMEA rows from <code>propagate_failure_modes</code>, in the module's sort order.</p>
<table><thead><tr><th>Tree</th><th>Availability [-]</th></tr></thead><tbody>{tree_rows}</tbody></table>
<p class="caption">Table 7. Per-tree availability from <code>availability_rollup</code>. Expected trees controlled {av['expected_trees_controlled']:.6f}; all trees {av['all_trees_availability']:.6f}; {av['enumerated_states']} states.</p>
<p>Signal budget from <code>signal_budget</code>: received {sb['received_level_db']:.3f} dB, margin {sb['margin_db']:.3f} dB, {'passes' if sb['passes'] else 'fails'}, maximum length {sb['max_length_km']:.3f} km. Displayed values are rounded; <a href="results.json">results.json</a> keeps unrounded API outputs.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> <code>reachable_tree_ids</code> built its fault sets with <code>set(...)</code>, so a bare string was split into characters. With one-letter node IDs, <code>disabled_nodes="ab"</code> disabled both SCMs without error; with longer IDs the call failed with a misleading unknown-ID message. A string or bytes value now raises ValueError [S, T].</li>
<li><b>F2, open.</b> Availability assumes statistically independent components. Common-cause failure is represented only by a shared node or link, so two umbilicals in one corridor are counted as independent [S].</li>
<li><b>F3, open.</b> Enumeration is exact but capped at 16 uncertain components (65,536 states); larger layouts are refused rather than approximated [S].</li>
<li><b>F4, open.</b> <code>FailureMode.loses_connectivity</code> is a caller judgement; partial loss (one function of an SCM) cannot be expressed [S].</li>
<li><b>F5, open.</b> Signal attenuation is a single caller value at the operating frequency; frequency dependence, noise, crosstalk and modem coding gain are not modelled [S].</li>
<li><b>F6, open.</b> No API 17F / ISO 13628-6 clause is mapped; standards compliance is NOT_EVALUATED because the standard text is not available to this package [S].</li>
<li>NOT_EVALUATED: hydraulic response time, electrical power budget, safety integrity level, failure rates and repair times, and any code acceptance check.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>F2 is recommended next: a common-cause group (a beta factor over named components) would stop corridor-shared umbilicals from being counted as independent. F6 needs the standard edition before any clause is cited. A Deckhand tool should expose <code>availability_rollup</code> and <code>propagate_failure_modes</code> together, since the FMEA single points explain the availability numbers.</p>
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


README = """# Subsea control systems module report

The [module report](index.html) reviews `src/digitalmodel/subsea/control_systems`
and works one synthetic two-tree multiplex topology with dual umbilicals by
hand: FMEA single points, a signal-loss budget and availability by state
enumeration. It records one fixed defect (a bare string fault set split into
characters) and five open findings. Connectivity is not physical qualification.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_control_systems_module_report.py --output-dir docs/reports/modules/control_systems
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_control_systems_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.
"""

def build(output_dir):
    """Write to a nonblank text path (str or PathLike) distinct from the working directory.

    Existing components must be directories and each `..` must have an existing parent.
    """
    # Keep the path as given. Non-strict resolve() can erase a missing
    # component before ".." and redirect writes through a broken link.
    output_dir = Path(output_dir)
    if not str(output_dir).strip() or "\0" in str(output_dir):
        raise ValueError("--output-dir must be a nonblank directory path without NUL")
    for part in (output_dir, *output_dir.parents):
        if part.name == ".." and not part.parent.is_dir():
            raise ValueError("--output-dir cannot traverse an unresolved directory")
        if os.path.lexists(part) and not part.is_dir():
            raise ValueError("--output-dir contains a broken link or a non-directory")
    # samefile() alone misses a link that reports its own file ID (seen on a
    # mounted-VHD Windows profile); strict resolve() of an existing path does not.
    if output_dir.exists() and (output_dir.samefile(".")
                                or output_dir.resolve(strict=True) == Path.cwd().resolve(strict=True)):
        raise ValueError("--output-dir cannot be the working directory")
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
    parser.add_argument("--output-dir", required=True)
    build(parser.parse_args().output_dir)


if __name__ == "__main__":
    main()
