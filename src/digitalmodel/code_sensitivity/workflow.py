"""YAML workflow ``code_sensitivity``: one module, one case, one chosen code.

    code_sensitivity:
      module: pressure_containment
      code: API RP 1111
      inputs: {...}
      outputs: {directory: results/code_sensitivity, summary_json: code_sensitivity_summary.json}
"""
from __future__ import annotations

import json
from pathlib import Path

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
    directory = Path(output_cfg.get("directory", "results/code_sensitivity"))
    if not directory.is_absolute():
        directory = Path(cfg.get("_config_dir_path", Path.cwd())) / directory
    directory.mkdir(parents=True, exist_ok=True)
    path = directory / output_cfg.get("summary_json", "code_sensitivity_summary.json")
    path.write_text(json.dumps(payload, indent=2, sort_keys=True) + "\n", encoding="utf-8")
    payload["summary_json"] = str(path)
    cfg["code_sensitivity"] = payload
    return cfg
