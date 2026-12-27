"""Durable workflow: vessel seakeeping operability from motion RAOs + a sea state.

For each degree of freedom (heave, roll, pitch, ...) the motion response
spectrum is formed from the DOF's motion RAO and a parametric wave spectrum
(JONSWAP / Pierson-Moskowitz / Bretschneider) via the standard linear transfer
``S_response(w) = |RAO(w)|^2 * S_wave(w)``; the significant motion amplitude
``s_1/3 = 2*sqrt(m0)`` is compared against an operability criterion across the
sea-state scatter, weighted by occurrence. Each DOF gets an operability
percentage. A sea state is jointly operable only when every DOF meets its
criterion in that state; the vessel passes when the joint operability meets the
required operability (issue #9111). The joint figure is never above the lowest
per-DOF figure, and can fall below it when DOFs fail in different sea states.

This wires the tested ``digitalmodel.hydrodynamics.seakeeping`` engine
(``operability_analysis``, ``compute_response_spectrum``, ``spectral_moments``,
``significant_amplitude``) into a durable workflow rather than reimplementing
it. Reference: PNA Vol III (Motions in Waves); DNV-RP-C205 (wave spectra).
"""

from __future__ import annotations

import csv
import math
from collections.abc import Mapping
from pathlib import Path
from typing import Any

from digitalmodel.common.limits import within_limit
from digitalmodel.common.validate import finite

REPO_ROOT = Path(__file__).resolve().parents[3]

_SPECTRA = {"jonswap", "pm", "bretschneider"}


def router(cfg: dict) -> dict:
    settings = cfg.get("vessel_seakeeping") or {}
    vessel = str(settings.get("vessel", "vessel"))
    spectrum_type = _spectrum_type(settings)
    gamma = _finite("gamma", settings.get("gamma", 3.3))
    required_operability = _positive(
        settings,
        "required_operability_pct",
        "vessel_seakeeping.required_operability_pct",
    )
    if required_operability > 100:
        raise ValueError("required_operability_pct must not exceed 100")
    rao_freqs = _rao_frequencies(settings)
    scatter = _scatter(settings)

    from digitalmodel.hydrodynamics.seakeeping import operability_analysis

    rows: list[dict[str, Any]] = []
    summaries: list[dict[str, Any]] = []
    per_dof_states: list[list[dict[str, Any]]] = []
    dofs = _dofs(settings, len(rao_freqs))
    for dof in dofs:
        name = dof["name"]
        criterion = dof["criterion"]
        result = operability_analysis(
            rao_freqs,
            dof["rao_amplitude"],
            scatter,
            {name: criterion},
            spectrum_type=spectrum_type,
            gamma=gamma,
        )
        # operability_pct counts a not-evaluated sea state as not operable
        # (lower bound); operability_upper_pct counts it as operable. A
        # requirement between the two bounds is not determined.
        operability_pct = result["operability_pct"]
        operability_upper_pct = result["operability_upper_pct"]
        not_evaluated_pct = result["not_evaluated_pct"]
        reasons = sorted({
            str(s["not_evaluated_reason"])
            for s in result["sea_state_results"]
            if s.get("not_evaluated_reason")
        })
        dof_status = _status(
            required_operability, operability_pct, operability_upper_pct
        )
        per_dof_states.append(result["sea_state_results"])
        for sea_state in result["sea_state_results"]:
            rows.append(
                {
                    "dof": name,
                    "unit": dof["unit"],
                    "hs": sea_state["hs"],
                    "tp": sea_state["tp"],
                    "probability": sea_state["probability"],
                    "significant_amplitude": sea_state["significant_amplitude"],
                    "criterion": criterion,
                    "operable": sea_state["operable"],
                    "not_evaluated_reason": sea_state.get("not_evaluated_reason", ""),
                }
            )
        summaries.append(
            {
                "dof": name,
                "unit": dof["unit"],
                "criterion": criterion,
                "operability_pct": operability_pct,
                "operability_upper_pct": operability_upper_pct,
                "not_evaluated_pct": not_evaluated_pct,
                "not_evaluated_reason": "; ".join(reasons),
                "required_operability_pct": required_operability,
                "passes": within_limit(required_operability, operability_pct),
                "status": dof_status,
            }
        )

    joint = _joint_operability(per_dof_states, scatter, [d["name"] for d in dofs])
    joint_status = _status(
        required_operability, joint["operability_pct"], joint["operability_upper_pct"]
    )
    governing = min(summaries, key=lambda item: item["operability_pct"])
    csv_path = _results_csv_path(cfg, settings)
    summary_path = _summary_csv_path(cfg, settings)
    _write_csv(csv_path, rows)
    _write_csv(summary_path, summaries)

    cfg["vessel_seakeeping"] = {
        "vessel": vessel,
        "spectrum_type": spectrum_type,
        "required_operability_pct": required_operability,
        "governing_dof": governing["dof"],
        "governing_operability_pct": governing["operability_pct"],
        "response_transfer": "S_response(w) = |RAO(w)|^2 * S_wave(w)",
        # Top-level pass/fail: the joint operability, where a sea state counts
        # only when every DOF meets its criterion in it, against the required
        # percentage. Drives the report's mitigation section. Joint bounds that
        # straddle the requirement leave the screen undetermined.
        "joint_operability_pct": joint["operability_pct"],
        "joint_operability_upper_pct": joint["operability_upper_pct"],
        "joint_sea_states": joint["sea_states"],
        "screening_status": joint_status,
        "dofs": summaries,
        "results_csv": _display_path(csv_path),
        "summary_csv": _display_path(summary_path),
    }
    cfg["screening_status"] = cfg["vessel_seakeeping"]["screening_status"]
    return cfg


def _status(required: float, lower_pct: float, upper_pct: float) -> str:
    if within_limit(required, lower_pct):
        return "pass"
    if not within_limit(required, upper_pct):
        return "fail"
    return "not_evaluated"


def _joint_operability(
    per_dof_states: list[list[dict[str, Any]]],
    scatter: list[dict[str, Any]],
    names: list[str],
) -> dict[str, Any]:
    """Probability-weighted share of sea states where every DOF is operable.

    A sea state is operable when every DOF is, not operable when any DOF is
    not, and not evaluated otherwise. ``operability_pct`` counts not-evaluated
    states as not operable (lower bound); ``operability_upper_pct`` as operable.
    """
    total = operable = upper = 0.0
    states = []
    for index, sea_state in enumerate(scatter):
        probability = sea_state["probability"]
        flags = [dof_states[index]["operable"] for dof_states in per_dof_states]
        failing = [n for n, f in zip(names, flags, strict=True) if f is not None and not f]
        if failing:
            verdict = False
        elif any(f is None for f in flags):
            verdict = None
        else:
            verdict = True
        total += probability
        operable += probability if verdict is True else 0.0
        upper += probability if verdict is not False else 0.0
        states.append({"hs": sea_state["hs"], "tp": sea_state["tp"],
                       "probability": probability, "operable": verdict,
                       "failing_dofs": failing})
    return {
        "operability_pct": operable / total * 100.0,
        "operability_upper_pct": upper / total * 100.0,
        "sea_states": states,
    }


def _spectrum_type(settings: dict[str, Any]) -> str:
    kind = str(settings.get("spectrum_type", "jonswap")).strip().lower()
    if kind not in _SPECTRA:
        raise ValueError(
            f"vessel_seakeeping spectrum_type must be one of {sorted(_SPECTRA)}; got {kind!r}"
        )
    return kind


def _rao_frequencies(settings: dict[str, Any]) -> Any:
    import numpy as np

    freqs = settings.get("rao_frequency_rad_s")
    if not isinstance(freqs, list) or len(freqs) < 2:
        raise ValueError(
            "vessel_seakeeping rao_frequency_rad_s must be a list of >=2 values"
        )
    values = [_finite("rao_frequency_rad_s", v) for v in freqs]
    if any(b <= a for a, b in zip(values, values[1:])):
        raise ValueError(
            "vessel_seakeeping rao_frequency_rad_s must be strictly increasing"
        )
    if values[0] <= 0.0:
        raise ValueError("vessel_seakeeping rao_frequency_rad_s must be positive")
    return np.asarray(values, dtype=float)


def _scatter(settings: dict[str, Any]) -> list[dict[str, Any]]:
    sea_states = settings.get("sea_states")
    if not isinstance(sea_states, list) or not sea_states:
        raise ValueError("vessel_seakeeping sea_states must be a non-empty list")
    scatter = []
    for index, entry in enumerate(sea_states):
        if not isinstance(entry, Mapping):
            raise ValueError(f"sea_states[{index}] must be a mapping")
        hs = _positive(entry, "hs", "sea_state.hs")
        tp = _positive(entry, "tp", "sea_state.tp")
        prob = _finite("sea_state.probability", entry.get("probability", 1.0))
        if prob < 0.0:
            raise ValueError("sea_state.probability must be non-negative")
        scatter.append({"hs": hs, "tp": tp, "probability": prob})
    total = sum(e["probability"] for e in scatter)
    if not math.isfinite(total) or total <= 0.0:
        raise ValueError(
            "vessel_seakeeping sea_state probabilities must sum to a finite positive value"
        )
    return scatter


def _dofs(settings: dict[str, Any], n_freqs: int) -> list[dict[str, Any]]:
    import numpy as np

    dofs = settings.get("dofs")
    if not isinstance(dofs, list) or not dofs:
        raise ValueError("vessel_seakeeping dofs must be a non-empty list")
    parsed = []
    for index, dof in enumerate(dofs):
        if not isinstance(dof, Mapping):
            raise ValueError(f"dofs[{index}] must be a mapping")
        name = str(dof.get("name", "")).strip()
        if not name:
            raise ValueError("each vessel_seakeeping dof needs a name")
        amplitude = dof.get("rao_amplitude")
        if not isinstance(amplitude, list) or len(amplitude) != n_freqs:
            raise ValueError(
                f"dof {name!r} rao_amplitude must be a list matching rao_frequency_rad_s "
                f"(length {n_freqs})"
            )
        amplitude = [_finite(f"dof {name!r} rao_amplitude", v) for v in amplitude]
        if min(amplitude) < 0.0:
            raise ValueError(f"dof {name!r} rao_amplitude must be non-negative")
        criterion = _positive(dof, "criterion", f"dof {name!r} criterion")
        parsed.append(
            {
                "name": name,
                "rao_amplitude": np.asarray(amplitude, dtype=float),
                "criterion": criterion,
                "unit": str(dof.get("unit", "")),
            }
        )
    return parsed


def _finite(label: str, value: Any) -> float:
    try:
        return finite(label, value)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc


def _positive(source: Mapping[str, Any], name: str, label: str) -> float:
    value = source.get(name)
    if value is None:
        raise ValueError(f"{label} is required")
    value = _finite(label, value)
    if value <= 0.0:
        raise ValueError(f"{label} must be positive")
    return value


def _results_csv_path(cfg: dict, settings: dict[str, Any]) -> Path:
    return _output_dir(cfg, settings) / f"{_input_stem(cfg)}_vessel_seakeeping.csv"


def _summary_csv_path(cfg: dict, settings: dict[str, Any]) -> Path:
    return (
        _output_dir(cfg, settings) / f"{_input_stem(cfg)}_vessel_seakeeping_summary.csv"
    )


def _output_dir(cfg: dict, settings: dict[str, Any]) -> Path:
    output_dir = Path(settings.get("output_dir", "results"))
    if not output_dir.is_absolute():
        output_dir = _config_dir(cfg) / output_dir
    return output_dir


def _config_dir(cfg: dict) -> Path:
    if cfg.get("_config_dir_path"):
        return Path(cfg["_config_dir_path"])
    if cfg.get("_config_file_path"):
        return Path(cfg["_config_file_path"]).parent
    return Path.cwd()


def _input_stem(cfg: dict) -> str:
    if cfg.get("_config_file_path"):
        return Path(cfg["_config_file_path"]).stem
    return str(cfg.get("basename", "vessel_seakeeping"))


def _write_csv(path: Path, rows: list[dict[str, Any]]) -> None:
    if not rows:
        raise ValueError("vessel_seakeeping cannot write empty results")
    path.parent.mkdir(parents=True, exist_ok=True)
    with path.open("w", newline="") as stream:
        writer = csv.DictWriter(stream, fieldnames=list(rows[0].keys()))
        writer.writeheader()
        writer.writerows(rows)


def _display_path(path: Path) -> str:
    resolved = path.resolve()
    try:
        return str(resolved.relative_to(REPO_ROOT.resolve()))
    except ValueError:
        return str(resolved)
