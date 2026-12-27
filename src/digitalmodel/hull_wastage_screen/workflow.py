"""Durable offline workflow and HTML hull-structure wastage analysis."""
from copy import deepcopy
from datetime import date
from html import escape
import json
from pathlib import Path

from .screen import assess
from .tm_csv import read_elements_csv


def _details(value, field="", ratios=False):
    """Render finite result values with report precision, escaping all text."""
    if isinstance(value, dict):
        return "<ul>" + "".join(
            f"<li>{escape(str(key))}: {_details(item, key, ratios or key == 'modulus_ratios')}</li>"
            for key, item in value.items()
        ) + "</ul>"
    if isinstance(value, list):
        if not value:
            return "None"
        return "<ul>" + "".join(f"<li>{_details(item)}</li>" for item in value) + "</ul>"
    if isinstance(value, float):
        if not ratios and field.endswith(("_m2", "_m3", "_m4")):
            return f"{value:#.4g}"
        return f"{value:.3f}"
    return escape(str(value))


def _pitting_report(check):
    fields = check.get("fields", {})
    if not fields:
        return _details(check)
    rows = []
    for key, field in fields.items():
        if "intensity_percent" not in field:
            rows.append(f'<tr><td>{escape(key)}</td><td colspan="6">{_details(field)}</td></tr>')
            continue
        rows.append(
            f"<tr><td>{escape(key)}</td><td>{field['pitted_cells']} / {field['total_cells']}</td>"
            f"<td>{field['pit_count']}</td><td>{field['intensity_percent']:.3f}</td>"
            f"<td>{escape(field['intensity_class'])}</td><td>{field['lower_bound_mm']:.3f}</td>"
            f"<td>{escape(field['status'])}</td></tr>"
        )
    return (
        '<table><tr><th>Element</th><th>Pitted cells / total</th><th>Pits</th>'
        '<th>Intensity (%)</th><th>Class</th><th>Minimum less uncertainty (mm)</th>'
        '<th>Disposition</th></tr>' + "".join(rows) + '</table>'
        '<p>Fields at or above the scattered limit require survey review. Missing grids '
        'prevent acceptance.</p>' + _details({k: v for k, v in check.items() if k != "fields"})
    )


_DEFAULT_NOTE = "Initial analysis of the supplied representative thickness inputs."


def _issue(block):
    """Revision, ISO date and note of this issue; the run date only if none is given."""
    issue = block.get("issue")
    if issue is None:
        return {"revision": "0", "date": date.today().isoformat(), "note": _DEFAULT_NOTE}
    if not isinstance(issue, dict):
        raise ValueError("issue must be a mapping of revision, date and note")
    unknown = set(issue) - {"revision", "date", "note"}
    if unknown:
        raise ValueError(f"unknown issue keys: {', '.join(sorted(map(str, unknown)))}")
    revision = issue.get("revision")
    if isinstance(revision, bool) or not isinstance(revision, (str, int)) or not str(revision).strip():
        raise ValueError("issue revision must be a nonempty string or integer")
    issued = issue.get("date")
    try:
        if not isinstance(issued, str):
            raise TypeError
        issued = date.fromisoformat(issued)
    except (TypeError, ValueError):
        raise ValueError("issue date must be an ISO date string, YYYY-MM-DD") from None
    note = issue.get("note", _DEFAULT_NOTE)
    if not isinstance(note, str) or not note.strip():
        raise ValueError("issue note must be a nonempty string")
    return {"revision": str(revision).strip(), "date": issued.isoformat(), "note": note.strip()}


def _report(result, issue):
    checks = result["checks"]
    rows = "".join(
        f"<tr><td>{escape(row['id'])}</td><td>{row['as_built_mm']:.3f}</td>"
        f"<td>{row['measured_mm']:.3f}</td><td>{row['diminution_mm']:.3f}</td>"
        f"<td>{row['allowable_margin_mm']:.3f}</td><td>{row['lower_bound_mm']:.3f}</td>"
        f"<td>{row['renewal_mm']:.3f}</td><td>{row['monitor_boundary_mm']:.3f}</td>"
        f"<td>{escape(row['status'])}</td></tr>"
        for row in result["elements"]
    )
    governing = ", ".join(item.replace(":", " ", 1) for item in result["governing"])
    governing = f"Governing findings · {governing}" if governing else "All supplied checks pass"
    return (
        '<!doctype html><html lang="en"><head><meta charset="utf-8">'
        '<meta name="viewport" content="width=device-width, initial-scale=1">'
        '<title>Hull-structure wastage analysis</title>'
        '<style>body{font:1rem/1.5 system-ui;color:#173249;max-width:72rem;margin:2rem auto;'
        'padding:0 1rem;overflow-wrap:anywhere}table{border-collapse:collapse;width:100%;'
        'font-variant-numeric:tabular-nums}th,td{padding:.5rem;border-bottom:1px solid #ccd7dd;'
        'text-align:right}th{background:#eaf2f6}th:first-child,td:first-child{text-align:left}'
        'strong{border-left:.3rem solid #287078;padding-left:.7rem}h2{margin-top:1.6rem}'
        '@media print{body{font-size:9pt}tr,h2{break-inside:avoid}}</style></head><body>'
        '<h1>Hull-structure wastage analysis</h1><h2>Summary</h2>'
        f"<p><strong>{escape(result['verdict'])}</strong></p><p>{escape(governing)}</p>"
        f"<p>Hull girder &middot; {escape(checks['global']['status'])} &nbsp; "
        f"Buckling &middot; {escape(checks['buckling']['status'])} &nbsp; "
        f"Grid checks &middot; {escape(checks['pitting']['status'])}</p>"
        f"<p>Shared FFS action &middot; {escape(result['decision']['action'])}</p>"
        '<p>Class survey review remains required.</p>'
        '<h2>Representative thickness measurements</h2>'
        '<table><tr><th>Element</th><th>As built (mm)</th><th>Measured (mm)</th>'
        '<th>Diminution (mm)</th><th>Allowance (mm)</th><th>Lower bound (mm)</th>'
        '<th>Renewal (mm)</th><th>Monitor below (mm)</th><th>Disposition</th></tr>'
        + rows + '</table>'
        '<p>Diminution uses the measured value. The lower bound deducts measurement '
        'uncertainty before checking renewal, monitoring and remaining strength.</p>'
        '<h2>Hull girder</h2>' + _details(checks["global"])
        + '<h2>Buckling</h2>' + _details(checks["buckling"])
        + '<h2>Pitting intensity</h2>' + _pitting_report(checks["pitting"])
        + '<h2>Method and basis</h2>'
        f"<p>Selected family &middot; {escape(result['rule_family'])}</p>"
        '<p>CSR renewal deducts corrosion and voluntary additions from as-built thickness. '
        'The reserve sets the monitoring band. The percentage family uses the supplied '
        'renewal thickness and the selected fraction of the allowable margin.</p>'
        + _details(result["limits"])
        + '<h2>CSR input deviations</h2>' + _details(result["csr_deviations"])
        + '<h2>Way forward</h2><p>Refer renewal findings for repair assessment. '
        'Arrange survey follow-up for monitoring findings. Resolve every NOT_EVALUATED '
        'check before accepting the screen.</p><h2>Limitations</h2>'
        + _details(result["limitations"]) + '<h2>Sources and selected basis</h2>'
        + _details(result["sources"]) + _details(result.get("ingestion", {}))
        + '<h2>Revision history</h2><table><tr><th>Revision</th><th>Date</th>'
        '<th>What changed and why</th></tr>'
        f"<tr><td>{escape(issue['revision'])}</td><td>{issue['date']}</td>"
        f"<td>{escape(issue['note'])}</td></tr></table>"
        '</body></html>'
    )


def _config_directory(cfg):
    if cfg.get("_config_dir_path"):
        return Path(cfg["_config_dir_path"])
    if cfg.get("_config_file_path"):
        return Path(cfg["_config_file_path"]).parent
    return Path.cwd()


def router(cfg):
    """Assess in memory and write the numeric record and escaped HTML analysis.

    The output directory is caller-controlled. Re-issues require retention of
    previous output directories. The optional ``issue`` mapping (``revision``,
    ``date`` as YYYY-MM-DD, ``note``) sets the HTML revision row; without it the
    row is revision 0 dated with the run date.
    """
    block = cfg["hull_wastage_screen"]
    issue = _issue(block)
    ingestion = None
    if "elements_csv" in block:
        if "elements" in block:
            raise ValueError("Supply either elements or elements_csv, never both")
        imported = read_elements_csv(block["elements_csv"], block.get("rule_family"),
                                     base_dir=_config_directory(cfg))
        # AttributeDict binds __dict__ to itself in its constructor. Deep-copying
        # the wrapper loses that binding and breaks the engine's cfg.Analysis.
        cfg = type(cfg)(deepcopy(dict(cfg)))
        block = cfg["hull_wastage_screen"]
        block["elements"] = imported["elements"]
        ingestion = imported["provenance"]
    result = assess(block)
    if ingestion is not None:
        result["ingestion"] = ingestion
    output = Path(block.get("output_dir", "results"))
    if not output.is_absolute():
        output = _config_directory(cfg) / output
    output.mkdir(parents=True, exist_ok=True)
    # Fail before overwriting any retained analysis or revision history.
    paths = [output / "hull-wastage.json", output / "hull-wastage.html"]
    payload = json.dumps(result, indent=2, allow_nan=False) + "\n"
    report = _report(result, issue)
    try:
        record = paths[0].open("x", encoding="utf-8")
    except FileExistsError:
        raise FileExistsError("Use a fresh output directory to retain previous analysis revisions") from None
    with record:
        try:
            html = paths[1].open("x", encoding="utf-8")
        except OSError:
            record.close()
            paths[0].unlink()
            raise
        with html:
            record.write(payload)
            html.write(report)
    block["result"] = result
    return cfg
