# ABOUTME: Engine router making the pure DNV-RP-C205 viv_screening calc callable under
# ABOUTME: basename "viv_parametric_screening" (digitalmodel#1505). kind: files, byte-stable.
"""Engine route for the synthetic VIV parametric screening pilot.

#1505 wires the pure, analytical, redistribution-free ``orcaflex/viv_screening.py``
(``VIVScreeningInput`` / ``BeamProperties`` / ``viv_screening`` /
``estimate_response_amplitude`` -- DNV-RP-C205 §9, DNV-RP-F105 §4-5, Blevins 1990)
into the engine under the NEW basename ``viv_parametric_screening``. It is modelled
EXACTLY on ``structural/buckling_workflow.BucklingParametricWorkflow`` -- the
byte-stable determinism-golden precedent:

* the output dir is resolved via :func:`_result_dir` = ``Analysis.result_folder`` if
  present else ``cfg["_config_dir_path"]/results``, which ``configure_embed`` rebases
  onto the injected throwaway ``root_folder`` on the #3307 embed path, so
  ``run_workflow._run_once`` writes only into the sandbox it ``rmtree``s (side-effect
  free) and ``extract_result(..., root=tmp)`` still finds the files for the golden;
* ``write_viv_outputs(..., timestamp=None)`` omits any wall-clock ``generated_at`` so
  ``results.json`` is byte-stable -- the property the reference golden relies on;
* a DNV-RP-C205 / DNV-RP-F105 ``citations`` sidecar is attached to the native payload.

The pure ``viv_screening.py`` module is consumed UNCHANGED. This adapter does NOT use
``workflows/parametric_run.py`` (whose ``_resolve_output_path`` hardcodes
``REPO_ROOT/results/parametric_run/...`` and is NOT embed-aware). The "parametric"
sweep is produced by EXTERNAL ``run_workflow("viv-parametric-screening", params=...)``
calls, one per synthetic variant.
"""

from __future__ import annotations

import json
from pathlib import Path
from typing import Any

import pandas as pd

from digitalmodel.common.workflow_inputs import refuse_unknown_keys
from digitalmodel.orcaflex.viv_screening import (
    CF_LOCK_IN_VR_LOW_MASS_RATIO,
    DECLARED_BEAM_INPUTS,
    DECLARED_SCREENING_INPUTS,
    BeamProperties,
    VIVScreeningInput,
    round_positive,
    viv_screening,
)

STANDARD = "DNV-RP-C205"
SECONDARY_STANDARD = "DNV-RP-F105"
MODULE_NAME = "digitalmodel.orcaflex.viv_screening_workflow"

# Fatigue-proxy exponent m: an S-N-slope-flavoured SCREENING surrogate exponent on the
# A/D amplitude ratio. NOT a certified fatigue life -- see the metrics `quality` note.
M_EXP = 3.0

# The public standards cited by the pure calc; surfaced as a provenance-liftable
# `citations` sidecar and retained verbatim in results.json (redistribution-free).
CITATIONS = [
    {"code_id": "DNV-RP-C205", "publisher": "DNV", "revision": "2010-10", "section": "9.1.7-9.1.8"},
    {"code_id": "DNV-RP-C205", "publisher": "DNV", "revision": "2019", "section": "9"},
    {"code_id": "DNV-RP-F105", "publisher": "DNV", "revision": "2017", "section": "4-5"},
]


def screening_response(res) -> tuple[float | None, float | None]:
    """Largest A/D over the checked modes and its fatigue proxy.

    Shared with the publication replay, so both use the same unrounded Vr.
    A stability failure has no established vibration response or proxy. Nor has a case
    with a mode in the lock-in band but outside the range of the response curve.
    """
    if res.disposition == "unstable":
        return None, None
    if any(check["a_d_ratio"] is None for check in res.details):
        return None, None
    a_d = max(check["a_d_ratio"] for check in res.details)
    frequency = res.details[0]["vortex_shedding_freq_Hz"]
    return a_d, None if frequency is None else round_positive(frequency * (a_d ** M_EXP), 6)


class VIVParametricScreeningWorkflow:
    """Engine adapter for the VIV screening calc (basename ``viv_parametric_screening``)."""

    def router(self, cfg: dict[str, Any]) -> dict[str, Any]:
        params = cfg.get("viv_parametric_screening", {}) or {}
        refuse_unknown_keys("viv_parametric_screening", params, ("input", "beam", "n_modes"))
        _require_declared(params)
        vin = VIVScreeningInput(**params["input"])
        if vin.lock_in_vr_range != CF_LOCK_IN_VR_LOW_MASS_RATIO:
            raise ValueError(
                f"lock_in_vr_range must be {CF_LOCK_IN_VR_LOW_MASS_RATIO}, the DNV-RP-C205 "
                "(2010) Sec. 9.1.7 band for risers and pipelines"
            )
        beam = BeamProperties(**params["beam"])
        n_modes = params.get("n_modes", 10)

        res = viv_screening(vin, beam, n_modes=n_modes)

        a_d, fatigue_proxy = screening_response(res)

        out_dir = _result_dir(cfg)
        # timestamp=None => no generated_at => byte-stable results.json (golden).
        written = write_viv_outputs(
            vin, beam, res, a_d, fatigue_proxy, out_dir, timestamp=None
        )

        cfg[cfg["basename"]] = {
            "standard": STANDARD,
            "screening_pass": res.screening_pass,
            "lock_in": any(r["cross_flow_lock_in"] or r["in_line_lock_in"] for r in res.details),
            "disposition": res.disposition,
            "critical_mode": res.critical_mode,
            "critical_vr": res.critical_vr,
            "a_d_ratio": a_d,
            "fatigue_proxy": fatigue_proxy,
            "result_folder": str(out_dir),
            "outputs": {key: str(path) for key, path in written.items()},
        }
        return cfg


def _require_declared(params: dict[str, Any]) -> None:
    """Reject illustrative model defaults standing in for case data (#3283 V09)."""
    missing = []
    for block, names in (("input", DECLARED_SCREENING_INPUTS), ("beam", DECLARED_BEAM_INPUTS)):
        values = params.get(block) or {}
        if not isinstance(values, dict):
            raise ValueError(f"viv_parametric_screening {block} must be a mapping")
        missing += [f"{block}.{name}" for name in names if values.get(name) is None]
    if missing:
        raise ValueError(
            "viv_parametric_screening requires declared physical inputs: " + ", ".join(missing)
        )


def _screening_payload(
    vin: VIVScreeningInput,
    beam: BeamProperties,
    res,
    a_d: float | None,
    fatigue_proxy: float | None,
    n_modes: int,
    timestamp: str | None,
) -> dict[str, Any]:
    """Assemble the native, byte-stable results payload (no wall-clock field)."""
    payload: dict[str, Any] = {
        "meta": {
            "standard": STANDARD,
            "secondary_standard": SECONDARY_STANDARD,
            "module": MODULE_NAME,
            "n_modes": n_modes,
            "units": {"length": "m", "velocity": "m/s", "frequency": "Hz"},
            "generated_by": "viv_parametric_screening",
            "preliminary": False,
        },
        "screening": {
            "screening_pass": res.screening_pass,
            "lock_in": any(r["cross_flow_lock_in"] or r["in_line_lock_in"] for r in res.details),
            "disposition": res.disposition,
            "critical_mode": res.critical_mode,
            "critical_vr": res.critical_vr,
            "a_d_ratio": a_d,
            "fatigue_proxy": fatigue_proxy,
            "stability_parameter_Ks": round(vin.stability_parameter, 3),
        },
        "input": {
            "outer_diameter": round(vin.outer_diameter, 4),
            "current_speed": round(vin.current_speed, 4),
            "reynolds_number": round(vin.reynolds_number, 0),
            **vin.shedding_details,
        },
        "beam": {
            "length": round(beam.length, 4),
            "outer_diameter": round(beam.outer_diameter, 4),
            "inner_diameter": round(beam.inner_diameter, 4),
            "mass_per_length": round(beam.mass_per_length, 4),
            "natural_frequency_1_Hz": (
                None if res.disposition == "unstable" else round(beam.natural_frequency(1), 4)
            ),
        },
        "modes": res.details,
        "citations": CITATIONS,
    }
    if timestamp is not None:
        payload["meta"]["generated_at"] = timestamp
    return payload


def write_viv_outputs(
    vin: VIVScreeningInput,
    beam: BeamProperties,
    res,
    a_d: float | None,
    fatigue_proxy: float | None,
    out_dir: str | Path,
    timestamp: str | None = None,
) -> dict[str, Path]:
    """Write results.json + cases.csv (per-mode table). Returns the written paths.

    ``timestamp=None`` (the golden path) omits ``meta.generated_at`` so results.json is
    byte-stable. Every numeric is already rounded (pydantic model rounding +
    :func:`estimate_response_amplitude`), so the content hash is cross-machine stable.
    """
    out_dir = Path(out_dir)
    out_dir.mkdir(parents=True, exist_ok=True)

    payload = _screening_payload(
        vin, beam, res, a_d, fatigue_proxy, res.modes_checked, timestamp
    )

    json_path = out_dir / "results.json"
    json_path.write_text(json.dumps(payload, indent=2), encoding="utf-8")

    csv_path = out_dir / "cases.csv"
    df = pd.DataFrame(res.details)
    if not res.details:
        # An instability disposition checks no modes. Retain a readable table.
        df = pd.DataFrame(columns=["mode", "natural_freq_Hz", "reduced_velocity", "a_d_ratio"])
    df.to_csv(csv_path, index=False)

    return {"results_json": json_path, "cases_csv": csv_path}


def _result_dir(cfg: dict[str, Any]) -> Path:
    """Engine-resolved result folder (embed-aware, exactly like BucklingParametricWorkflow).

    On the durable CLI path this is ``<config dir>/results``; on the #3307 embed path it
    is the injected ``root_folder/results`` (configure_embed rebases both
    ``Analysis.result_folder`` and ``_config_dir_path`` onto the injected root).
    """
    analysis = cfg.get("Analysis", {}) or {}
    result_folder = analysis.get("result_folder")
    if result_folder:
        return Path(result_folder)
    config_dir = cfg.get("_config_dir_path")
    return (Path(config_dir) if config_dir else Path.cwd()) / "results"
