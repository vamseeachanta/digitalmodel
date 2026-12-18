# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.
"""Generate docs/api/ffs/ffs-readiness.html without engineering calculations."""

import argparse
from html import escape
from pathlib import Path
from posixpath import relpath
from urllib.parse import quote

import yaml

from digitalmodel.asset_integrity import offering_catalog as oc

REPO = Path(__file__).resolve().parents[2]
PAGE = "docs/api/ffs/ffs-readiness.html"
REVIEW = "docs/domains/asset-integrity/ffs-readiness-review-2026-09-25.md"
REGISTRY = "docs/registry/workflows.yaml"
# mkdocs publishes docs/api only (docs_dir), so a repository file outside it is linked
# to its source on the default branch; a page inside it keeps a relative link.
PUBLISHED_ROOT = "docs/api/"
REPOSITORY_FILES = "https://github.com/vamseeachanta/digitalmodel/blob/main/"
# Explicit identities prevent a renamed historical row silently losing its score.
HISTORICAL = dict(zip((
    "Metal-loss coordinator (L1/L2, GML/LML, decision, report)",
    "Measurement sufficiency", "Level 3 escalation handoff", "Legacy API 579 GML/LML",
    "Corroded pipe B31G / Mod B31G / RSTRENG", "RSTRENG 2D river-bottom",
    "DNV-RP-F101 single / PSF / interacting", "Circumferential defect", "Pitting",
    "Dents / dent-gouge", "Crack-like flaw Level 2 FAD", "Legacy BS 7910 flaw limits",
    "Crack growth (Paris)", "Riser-joint FFS on real C-scans", "RBI screening",
    "Composite repair selector", "Inspection planning", "Acceptance curves + lookup",
    "RSF calculations",
), (
    "ffs-metal-loss", "measurement-sufficiency", "level3-handoff", "api579-legacy",
    "corroded-pipe", "rstreng-2d", "dnv-f101", "circumferential", "pitting", "dents",
    "crack-fad", "legacy-bs7910", "crack-growth", "riser-joint-ffs", "rbi",
    "composite-repair", "inspection-planning", "acceptance-curves-lookup", "rsf-calculations",
), strict=True))


def historical_rows(review):
    """Read only the historical matrix; reject unknown identities and scores."""
    matrix = review.split("## Matrix\n", 1)[1].strip().split("\n\n", 1)[0]
    rows = {}
    for line in matrix.splitlines()[2:]:
        cells = [cell.strip() for cell in line.strip("|").split("|")]
        label, score = cells[0], cells[-1]
        if label not in HISTORICAL or score not in {"R0 (#2160)", "R1", "R2", "R3", "R3-", "R4*"}:
            raise ValueError("Unknown historical evidence label or score")
        key = HISTORICAL[label]
        if key in rows:
            raise ValueError("Duplicate historical evidence")
        rows[key] = (label, score)
    if set(rows) != set(HISTORICAL.values()):
        raise ValueError("Incomplete historical evidence")
    return rows


def evidence_targets(cat, registry):
    """Collect explicit validation records, executable tests and example inputs."""
    workflows = {row["id"]: row["input"] for row in registry["workflows"]}
    return {REVIEW} | {
        path for engine in cat.ffs["engines"].values()
        for path in (engine.get("validation"), workflows.get(engine.get("workflow")),
                     engine.get("test", "").partition("::")[0])
        if path
    }


def available_evidence(repo, cat, registry):
    """Record missing evidence as a gap without importing assessment engines."""
    return {path for path in evidence_targets(cat, registry) if (repo / path).is_file()}


def render(cat, review, registry, available):
    """Return deterministic HTML from selected public fields and evidence presence."""
    historical = historical_rows(review)
    workflows = {row["id"]: row["input"] for row in registry["workflows"]}

    def link(path, label):
        if path.startswith(PUBLISHED_ROOT):
            href = quote(relpath(path, "docs/api/ffs"))
        else:
            href = REPOSITORY_FILES + quote(path)
        return f'<a href="{escape(href, quote=True)}">{escape(label)}</a>'

    lines = [
        '<!doctype html><html lang="en"><head><meta charset="utf-8">',
        '<meta name="viewport" content="width=device-width, initial-scale=1">',
        '<title>FFS readiness evidence</title>',
        '<style>body{font:1rem system-ui;margin:2rem auto;padding:0 1rem;max-width:86rem;color:#182b40;line-height:1.5}',
        'table{border-collapse:collapse;width:100%}th,td{border:1px solid #ccd5df;padding:.6rem;text-align:left;vertical-align:top}',
        'th{background:#edf3f8}thead th{background:#163958;color:white}a{color:#055f93}',
        'code{overflow-wrap:anywhere}caption{text-align:left;font-size:1.3em;font-weight:bold;margin:1rem 0}',
        '.matrix{overflow:auto}small{display:block;font-weight:400;overflow-wrap:anywhere}',
        '.matrix small+br{display:none}.matrix a{display:inline-block}',
        '@media(max-width:48rem){.matrix thead{position:absolute;clip-path:inset(100%)}',
        '.matrix tr,.matrix th,.matrix td{display:block}.matrix tr{margin-bottom:1rem}',
        '.matrix td:empty{display:none}.matrix td:nth-child(2):before{content:"Review score  ";font-weight:bold}',
        '.matrix td:nth-child(3):before{content:"Catalog status  ";font-weight:bold}}',
        '</style></head><body>',
        '<!-- GENERATED: python scripts/ffs/build_ffs_readiness.py --output docs/api/ffs/ffs-readiness.html -->',
        '<h1>FFS readiness evidence</h1>',
        '<p>Historical scores describe the 2026-09-25 review, amended 2026-09-27. They do not establish current qualification.',
        'Current catalog status is shown separately. Unscored engines are marked Not Evaluated.</p>',
        link(REVIEW, 'Read the historical review'),
    ]
    campaign = workflows.get("ffs-campaign-demo")
    if campaign in available:
        lines.extend([
            '<h2>Inspection campaign</h2>',
            '<p>Follow five synthetic components from field measurements to risk ranking, repair candidates and next inspection.',
            link("docs/api/ffs/ffs-campaign-demo.html", "Open the offline report"),
            '·', link(campaign, "View the input"), '</p>',
            f'<p>Run from the repository root with <code>python -m digitalmodel {escape(campaign)}</code>.</p>',
        ])
    lines.extend([
        '<h2>Reading the matrix</h2>',
        '<p>R0 covers code alone or ineffective tests. R1 adds effective tests, R2 a validation record,',
        'R3 a workflow and R4 a committed report and public page. R4* applies only to the legacy path.',
        'R3- is retained as recorded for inspection planning.</p>',
        '<p>Use the commands below from the repository root. A test demonstrates engine behavior,',
        'and each validation record describes the limits of its comparisons.</p>',
        '<div class="matrix"><table><caption>FFS readiness matrix</caption>',
        '<thead><tr><th>Engine / capability</th><th>Historical score (2026-09-25)</th>',
        '<th>Current catalog status</th><th>Evidence</th><th>Limits</th></tr></thead><tbody>',
    ])
    for key in [*historical, *sorted(set(cat.ffs["engines"]) - set(historical))]:
        engine = cat.ffs["engines"].get(key, {})
        label, score = historical.get(key, (key, "Not Evaluated"))
        evidence = []
        workflow = workflows.get(engine.get("workflow"))
        test = engine.get("test", "")
        test_path = test.partition("::")[0]
        if workflow in available:
            evidence.append(link(workflow, f'{engine["workflow"]} input')
                            + f'<small><code>python -m digitalmodel {escape(workflow)}</code></small>')
        elif test_path in available:
            evidence.append(link(test_path, 'Run tests')
                            + f'<small><code>python -m pytest "{escape(test)}"</code></small>')
        else:
            evidence.append('Evidence gap: workflow unavailable')
        validation = engine.get("validation")
        evidence.append(link(validation, "Validation record") if validation in available else
                        'Evidence gap: validation unavailable')
        note = engine.get("note", "")
        if key == "riser-joint-ffs":
            note = "anonymized C-scan composition record; independent multi-asset qualification not established"
        limits = "; ".join(filter(None, (engine.get("caveat"), note)))
        module = escape(engine.get("module", ""))
        lines.append(f'<tr data-engine="{escape(key, quote=True)}"><th scope="row">{escape(label)}<small>{module}</small></th>'
                     f'<td>{escape(score)}</td><td>{escape(engine.get("status", "Not in FFS catalog"))}</td>'
                     f'<td>{"<br>".join(evidence)}</td><td>{escape(limits)}</td></tr>')
    return "\n".join([
        *lines, '</tbody></table></div>',
        '<h2>Revision history</h2><table><tr><th>Revision</th><th>Date</th><th>Change and reason</th></tr>',
        '<tr><td>2</td><td>2026-12-14</td><td>Add the campaign, category checks and runnable engine evidence.</td></tr>',
        '<tr><td>1</td><td>2026-11-16</td><td>Publish dated scores with current evidence links and explicit gaps.</td></tr>',
        '</table></body></html>', '',
    ])


def main():
    """Write one UTF-8 page to an explicit destination."""
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output", required=True, type=Path)
    args = parser.parse_args()
    cat = oc.load()
    registry = yaml.safe_load((REPO / REGISTRY).read_text(encoding="utf-8"))
    text = render(cat, (REPO / REVIEW).read_text(encoding="utf-8"), registry,
                  available_evidence(REPO, cat, registry))
    args.output.parent.mkdir(parents=True, exist_ok=True)
    args.output.write_text(text, encoding="utf-8", newline="\n")


if __name__ == "__main__":
    main()
