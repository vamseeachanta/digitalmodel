"""Run the bundled mudmat installation example without writing to the demo tree."""

import json
import sys
from collections import Counter
from itertools import product
from pathlib import Path
from threading import Lock

from digitalmodel.common.input_keys import ENGINE_KEYS, FREE_FIELDS

_IMPORT_LOCK = Lock()


def _load_demo():
    """Keep the demo and its imports from creating bytecode under examples/."""
    with _IMPORT_LOCK:
        previous = sys.dont_write_bytecode
        try:
            sys.dont_write_bytecode = True
            from examples.demos.gtm import demo_03_deepwater_mudmat_installation as demo
            from examples.demos.gtm.sweep_config_demo03 import load_demo03_config
        finally:
            sys.dont_write_bytecode = previous
    return demo, load_demo03_config


def run_mudmat_installation(cfg: dict) -> dict:
    """Run only a dict with mudmat_installation.sweep set to the string 'baseline'.

    Analysis.result_folder must be a nonblank path string or Path. Only engine
    settings and descriptive metadata may accompany the sweep. No engineering
    scalars or arrays are accepted, even for keys used by other workflows.
    """
    options = cfg.get("mudmat_installation") if isinstance(cfg, dict) else None
    if (
        not isinstance(options, dict)
        or set(options) != {"sweep"}
        or not isinstance(options["sweep"], str)
        or options["sweep"] != "baseline"
    ):
        raise ValueError("mudmat_installation requires only sweep: baseline")
    overrides = cfg.keys() - ENGINE_KEYS - FREE_FIELDS - {"mudmat_installation"}
    if overrides:
        names = ", ".join(sorted(map(str, overrides)))
        raise ValueError(f"mudmat_installation baseline does not accept overrides: {names}")
    analysis = cfg.get("Analysis")
    folder = analysis.get("result_folder") if isinstance(analysis, dict) else None
    if not isinstance(folder, (str, Path)) or not str(folder).strip():
        raise ValueError("Analysis.result_folder must be a directory path")

    demo, load_demo03_config = _load_demo()
    baseline = load_demo03_config(demo.BASELINE_CONFIG_PATH)
    vessels = json.loads(baseline.vessels_path.read_text(encoding="utf-8"))["vessels"]
    structures = json.loads(baseline.mudmats_path.read_text(encoding="utf-8"))["structures"]
    cases, _ = demo.run_parametric_sweep(vessels, structures, config=baseline)

    # The demo can return an ERROR case instead of raising on a failed phase.
    expected = product(baseline.vessels, baseline.depths, baseline.mudmats, baseline.hs)
    actual = [
        (c.get("vessel_name"), c.get("water_depth_m"), c.get("structure_name"), c.get("hs_m"))
        for c in cases
    ]
    if not cases or actual != list(expected) or any(
        c.get("overall_status") not in ("GO", "MARGINAL", "NO_GO")
        or set(c.get("phases") or {}) != set(demo.PHASE_NAMES)
        for c in cases
    ):
        raise ValueError("incomplete mudmat installation sweep")

    counts = Counter(c["overall_status"] for c in cases)
    status = "fail" if counts["NO_GO"] else "warning" if counts["MARGINAL"] else "pass"
    summary = {
        "screening_status": status,
        "notice": "Screening result. Verify with a qualified engineer before use.",
        "counts": counts,
        "cases": demo.serialise_results(cases),
    }
    path = Path(folder) / "mudmat_installation_summary.json"
    path.write_text(json.dumps(summary, allow_nan=False, indent=2), encoding="utf-8")
    cfg["screening_status"] = status
    cfg["outputs"] = {"summary_json": str(path)}
    return cfg
