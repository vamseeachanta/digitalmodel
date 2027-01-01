"""Run the bundled mudmat installation example without writing to the demo tree."""

import json
import sys
from collections import Counter
from itertools import product
from pathlib import Path
from threading import Lock
from typing import Annotated, Literal

from pydantic import BaseModel, ConfigDict, Field, StringConstraints, create_model

from digitalmodel.common.input_keys import FREE_FIELDS
from digitalmodel.common.validate import positive

_IMPORT_LOCK = Lock()

# Validate caller fields before the engine fills in Analysis and overwrite defaults.
_Text = Annotated[str, StringConstraints(pattern=r"\S")]
_Metadata = create_model(
    "_Metadata",
    __config__=ConfigDict(extra="forbid", strict=True),
    basename=(Literal["mudmat_installation"], "mudmat_installation"),
    **{
        name: (_Text | list[_Text] if name in {"tags", "references"} else _Text, None)
        for name in sorted(FREE_FIELDS)
    },
)


class _NestedMetadata(_Metadata):
    """Only the nested label becomes part of the log and YAML filenames."""

    label: str = Field(default=None, pattern=r"^[A-Za-z0-9_-]+$", max_length=64)


class _Overwrite(BaseModel, extra="forbid", strict=True):
    output: bool = False


class _Config(BaseModel, extra="forbid", strict=True):
    overwrite: _Overwrite = Field(default_factory=_Overwrite)


class _Default(BaseModel, extra="forbid", strict=True):
    log_level: str = Field(default="INFO", pattern=r"(?i)^(debug|info|warning|error|critical)$")
    config: _Config = Field(default_factory=_Config)


class _EngineAnalysis(BaseModel, extra="forbid", strict=True):
    """The engine supplies all Analysis fields when it configures the workflow."""


class _Analysis(_EngineAnalysis):
    result_folder: _Text | Path


class _Baseline(BaseModel, extra="forbid", strict=True):
    sweep: Literal["baseline"]


class MudmatInput(_Metadata):
    """Only the baseline selector, engine options and descriptive fields are inputs."""

    model_config = ConfigDict(title="Mudmat installation baseline sweep")
    mudmat_installation: _Baseline
    Analysis: _EngineAnalysis = Field(default_factory=_EngineAnalysis)
    default: _Default = Field(default_factory=_Default)
    meta: _NestedMetadata = Field(default_factory=_NestedMetadata)
    quiet: bool = False
    verbose: bool = False
    config_file: _Text = Field(default="", alias="_config_file_path")
    config_dir: _Text = Field(default="", alias="_config_dir_path")


class _RunInput(MudmatInput):
    Analysis: _Analysis


def _load_demo():
    """Load the fixed demo and its siblings from this checkout without writing bytecode."""
    demo_dir = str(Path(__file__).resolve().parents[3] / "examples" / "demos" / "gtm")
    with _IMPORT_LOCK:
        previous = sys.dont_write_bytecode
        sys.path.insert(0, demo_dir)
        try:
            sys.dont_write_bytecode = True
            import demo_03_deepwater_mudmat_installation as demo
            from sweep_config_demo03 import load_demo03_config
        finally:
            sys.dont_write_bytecode = previous
            sys.path.remove(demo_dir)
    return demo, load_demo03_config


def run_mudmat_installation(cfg: dict) -> dict:
    """Run only a dict with mudmat_installation.sweep set to the string 'baseline'.

    Analysis.result_folder must be a nonblank path string or Path. Only engine
    settings and descriptive metadata may accompany the sweep. No engineering
    scalars or arrays are accepted, even for keys used by other workflows.
    """
    folder = _RunInput.model_validate(cfg).Analysis.result_folder

    demo, load_demo03_config = _load_demo()
    baseline = load_demo03_config(demo.BASELINE_CONFIG_PATH)
    vessels = json.loads(baseline.vessels_path.read_text(encoding="utf-8"))["vessels"]
    structures = json.loads(baseline.mudmats_path.read_text(encoding="utf-8"))["structures"]
    cases, _ = demo.run_parametric_sweep(vessels, structures, config=baseline)

    # The demo can return an ERROR case instead of raising on a failed phase.
    expected = product(baseline.vessels, baseline.depths, baseline.mudmats, baseline.hs)
    # Equality alone would accept True in place of a 1 m wave height.
    try:
        actual = [
            (c.get("vessel_name"), positive("water_depth_m", c.get("water_depth_m")),
             c.get("structure_name"), positive("hs_m", c.get("hs_m")))
            for c in cases
        ]
    except (TypeError, ValueError) as exc:
        raise ValueError(f"incomplete mudmat installation sweep: {exc}") from exc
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
