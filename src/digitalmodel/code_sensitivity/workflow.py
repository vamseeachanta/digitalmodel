"""YAML workflow ``code_sensitivity``: one module, one case, one chosen code.

    code_sensitivity:
      module: pressure_containment
      code: API RP 1111
      inputs: {...}
      outputs: {directory: results/code_sensitivity, summary_json: code_sensitivity_summary.json,
                report_html: code_sensitivity_report.html, report_revision: r1}

``report_html`` (optional) also writes the calculation-report template: one-page answer,
code spread and sign-off, FEA capacity, working behind (``code_sensitivity.report``).
"""
from __future__ import annotations

import json

from digitalmodel.common.output_paths import output_paths

from . import code_sensitivity

_KEYS = {"module", "code", "inputs", "outputs", "case"}


def router(cfg: dict) -> dict:
    settings = dict(cfg.get("code_sensitivity") or {})
    unknown = sorted(set(settings) - _KEYS)
    if unknown:
        raise ValueError(f"code_sensitivity: unknown keys {unknown}; use {sorted(_KEYS)}")
    for key in ("module", "code"):
        if not settings.get(key):
            raise ValueError(f"code_sensitivity: '{key}' is required")
    output_cfg = dict(settings.get("outputs") or {})
    result = code_sensitivity(settings["module"], settings.get("inputs") or {}, settings["code"])
    payload = {**({"case": settings["case"]} if settings.get("case") else {}), "result": result}
    path, report_path = output_paths(cfg, output_cfg, "results/code_sensitivity",
                                     "code_sensitivity_summary.json", html=True)
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(json.dumps(payload, indent=2, sort_keys=True) + "\n", encoding="utf-8")
    payload["summary_json"] = str(path)
    if report_path is not None:
        from .report import write_report

        report = write_report(result, report_path,
                              revision=output_cfg.get("report_revision"))
        payload["report_html"] = str(report)
    cfg["code_sensitivity"] = payload
    return cfg
