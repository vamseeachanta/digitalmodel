"""Durable workflow for frequency-domain (spectral) fatigue screening.

Wires the tested spectral-fatigue library (digitalmodel.fatigue.spectral_fatigue)
into a registry workflow: stress response PSD -> spectral moments -> damage
estimator (Dirlik default; narrow-band / Wirsching-Light / Benasciutti-Tovo) ->
DNV-RP-C203 S-N -> damage accumulated over sea states by occurrence.
"""

from __future__ import annotations

import csv
import math
import os
import shutil
import tempfile
from pathlib import Path
from typing import Any

from filelock import FileLock, SoftFileLock

from digitalmodel.common.limits import within_limit
from digitalmodel.common.validate import finite
from digitalmodel.fatigue.design_fatigue_factor import required_calculated_life
from digitalmodel.fatigue.spectral_fatigue import (
    _MAX_LOG10_INTERCEPT,
    benasciutti_tovo_damage,
    compute_spectral_moments,
    dirlik_damage,
    narrow_band_damage,
    wirsching_light_damage,
)

from ._occurrence import occurrence_weight


REPO_ROOT = Path(__file__).resolve().parents[3]
_TOTAL_EPSILON = 1e-12  # Floating-point allowance at the 1e-3 rounding boundary.

# Damage estimators, keyed by config name. All share the signature
# (moments, sn_slope, sn_intercept, duration) -> SpectralFatigueResult.
METHODS = {
    "dirlik": dirlik_damage,
    "narrow_band": narrow_band_damage,
    "wirsching_light": wirsching_light_damage,
    "benasciutti_tovo": benasciutti_tovo_damage,
}


def router(cfg: dict) -> dict:
    settings = cfg.get("spectral_fatigue") or {}
    design_life_years = _positive_float(settings, "design_life_years")
    dff = _positive_float(settings, "dff")
    damage_fn, method_name = _method(settings)
    sn_slope, sn_intercept = _sn_curve(settings)

    rows: list[dict[str, Any]] = []
    summaries: list[dict[str, Any]] = []
    for location in _locations(settings):
        location_rows, summary = _evaluate_location(
            location, damage_fn, method_name, sn_slope, sn_intercept,
            design_life_years, dff,
        )
        rows.extend(location_rows)
        summaries.append(summary)

    governing = min(summaries, key=lambda item: item["margin"])
    csv_path = _results_csv_path(cfg, settings)
    summary_path = _summary_csv_path(cfg, settings)
    _write_pair(csv_path, rows, summary_path, summaries)

    cfg["spectral_fatigue"] = {
        "design_life_years": design_life_years,
        "dff": dff,
        "method": method_name,
        "sn_curve": {"slope": sn_slope, "log_intercept": sn_intercept},
        "governing_location": governing["location_id"],
        "governing_margin": governing["margin"],
        "governing_fatigue_life_years": governing["fatigue_life_years"],
        # Top-level pass/fail (governing location is worst-case): drives the
        # report template's mitigation-on-fail section.
        "screening_status": "pass" if all(s["passes"] for s in summaries) else "fail",
        "locations": summaries,
        "results_csv": _display_path(csv_path),
        "summary_csv": _display_path(summary_path),
    }
    cfg["screening_status"] = cfg["spectral_fatigue"]["screening_status"]
    return cfg


def _evaluate_location(
    location: dict[str, Any],
    damage_fn: Any,
    method_name: str,
    sn_slope: float,
    sn_intercept: float,
    design_life_years: float,
    dff: float,
) -> tuple[list[dict[str, Any]], dict[str, Any]]:
    required_years = required_calculated_life(design_life_years, dff)
    location_id = str(location.get("id", location.get("name", "location")))
    sea_states = _sea_states(location, location_id)
    fractions = _occurrence_fractions(sea_states, location_id)
    rows: list[dict[str, Any]] = []
    for index, (sea_state, occurrence) in enumerate(zip(sea_states, fractions)):
        frequency, psd = _psd(sea_state, location_id)
        moments = compute_spectral_moments(frequency, psd)
        # Calm states retain their exposure, but have no cycles or bandwidth.
        damage = 0.0
        if moments.m0 > 0:
            if moments.m2 == 0:
                raise ValueError(f"{location_id} PSD has energy only at zero frequency")
            damage = damage_fn(moments, sn_slope, sn_intercept, duration=1.0).damage_per_year
        contribution = damage * occurrence
        rows.append(
            {
                "location_id": location_id,
                "sea_state_index": index,
                "occurrence_fraction": occurrence,
                "method": method_name,
                "rms_stress_MPa": moments.rms,
                "bandwidth_parameter": moments.bandwidth_parameter if moments.m0 else None,
                "peak_rate_Hz": moments.nu_p if moments.m0 else 0.0,
                "damage_per_year_full": damage,
                "damage_per_year_weighted": contribution,
            }
        )

    annual_damage = sum(row["damage_per_year_weighted"] for row in rows)
    if not math.isfinite(annual_damage):
        raise ValueError(f"{location_id} accumulated damage must be finite")
    if annual_damage <= 0.0:
        raise ValueError(f"{location_id} accumulated zero damage; check the PSD inputs")
    fatigue_life_years = 1.0 / annual_damage
    margin = fatigue_life_years / required_years
    summary = {
        "location_id": location_id,
        "method": method_name,
        "annual_damage": annual_damage,
        "fatigue_life_years": fatigue_life_years,
        "required_life_years": required_years,
        "margin": margin,
        "passes": within_limit(1.0, margin),
    }
    return rows, summary


def _method(settings: dict[str, Any]) -> tuple[Any, str]:
    name = str(settings.get("method", "dirlik")).strip().lower()
    if name not in METHODS:
        raise ValueError(
            f"spectral_fatigue method must be one of {sorted(METHODS)}; got {name!r}"
        )
    return METHODS[name], name


def _sn_curve(settings: dict[str, Any]) -> tuple[float, float]:
    sn = settings.get("sn_curve") or {}
    slope = _positive_float(sn, "slope", "sn_curve.slope")
    intercept = _positive_float(sn, "log_intercept", "sn_curve.log_intercept")
    if intercept > _MAX_LOG10_INTERCEPT:
        raise ValueError(f"sn_curve.log_intercept must be log10(a) <= {_MAX_LOG10_INTERCEPT:g}")
    return slope, intercept


def _locations(settings: dict[str, Any]) -> list[dict[str, Any]]:
    locations = settings.get("locations")
    if not isinstance(locations, list) or not locations:
        raise ValueError("spectral_fatigue locations must be a non-empty list")
    return locations


def _sea_states(location: dict[str, Any], location_id: str) -> list[dict[str, Any]]:
    sea_states = location.get("sea_states")
    if not isinstance(sea_states, list) or not sea_states:
        raise ValueError(f"{location_id} sea_states must be a non-empty list")
    return sea_states


def _psd(sea_state: dict[str, Any], location_id: str) -> tuple[list[float], list[float]]:
    frequency = sea_state.get("frequency_Hz")
    psd = sea_state.get("stress_psd_MPa2_Hz")
    if not isinstance(frequency, list) or not isinstance(psd, list):
        raise ValueError(
            f"{location_id} sea_state needs list frequency_Hz and stress_psd_MPa2_Hz"
        )
    if len(frequency) != len(psd) or len(frequency) < 2:
        raise ValueError(
            f"{location_id} frequency_Hz and stress_psd_MPa2_Hz must be equal-length (>=2)"
        )
    frequency = [_finite("frequency_Hz", v) for v in frequency]
    psd = [_finite("stress_psd_MPa2_Hz", v) for v in psd]
    if frequency[0] < 0 or any(b <= a for a, b in zip(frequency, frequency[1:])):
        raise ValueError(f"{location_id} frequency_Hz must be nonnegative and strictly increasing")
    if min(psd) < 0:
        raise ValueError(f"{location_id} stress_psd_MPa2_Hz must be nonnegative")
    return frequency, psd


def _occurrence_fractions(sea_states: list[dict[str, Any]], location_id: str) -> list[float]:
    """Return annual time fractions. A location may represent a partial year."""
    fractions = []
    for index, state in enumerate(sea_states):
        label = f"{location_id} sea_states[{index}].occurrence_fraction"
        if len(sea_states) > 1 and "occurrence_fraction" not in state:
            raise ValueError(f"{label} is required for multiple sea states")
        value = state.get("occurrence_fraction", 1.0)
        fractions.append(occurrence_weight(value, label))
    # Keep the published weights. Above one year this is conservative: damage
    # exceeds the normalized result by at most 0.1%, apart from roundoff.
    total = math.fsum(fractions)
    if total - 1.0 > 1e-3 + _TOTAL_EPSILON:
        raise ValueError(
            f"{location_id} occurrence_fraction total {total!r} exceeds one year plus 1e-3 tolerance"
        )
    if not any(fractions):
        raise ValueError(f"{location_id} has zero total occurrence_fraction; no exposure to screen")
    return fractions


def _finite(label: str, value: Any) -> float:
    try:
        return finite(label, value)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc


def _positive_float(source: dict[str, Any], name: str, label: str | None = None) -> float:
    label = label or name
    value = source.get(name)
    if value is None:
        raise ValueError(f"spectral_fatigue {label} is required")
    value = _finite(label, value)
    if value <= 0.0:
        raise ValueError(f"spectral_fatigue {label} must be positive")
    return value


def _results_csv_path(cfg: dict, settings: dict[str, Any]) -> Path:
    return _output_dir(cfg, settings) / f"{_input_stem(cfg)}_spectral_fatigue.csv"


def _summary_csv_path(cfg: dict, settings: dict[str, Any]) -> Path:
    return _output_dir(cfg, settings) / f"{_input_stem(cfg)}_spectral_fatigue_summary.csv"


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
    return str(cfg.get("basename", "spectral_fatigue"))


def _write_pair(detail: Path, rows: list[dict], summary: Path, summaries: list[dict]) -> None:
    """Publish nonempty, validated router rows to distinct CSV paths in one directory.

    Writers can stage independently. The detail path identifies the pair, so
    only one writer can snapshot, replace or restore it at a time, including
    across processes. The OS releases ownership on process exit, even if the
    lock file remains. Unsupported locks and the 60-second timeout leave both
    CSVs unchanged. A failed restore leaves its backup beside the detail.
    """
    detail.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(dir=detail.parent) as directory:
        stage = Path(directory)
        staged_detail, staged_summary = stage / detail.name, stage / summary.name
        _write_csv(staged_detail, rows)
        _write_csv(staged_summary, summaries)

        with FileLock(detail.with_name(f".{detail.name}.lock"), timeout=60) as lock:
            # FileLock can fall back during acquisition. PID-based recovery
            # can rename a live writer's lock after reading a stale owner.
            if isinstance(lock, SoftFileLock):
                raise OSError(f"OS locking is required to publish {detail} and {summary}")
            backup = None
            try:
                if detail.exists():
                    with tempfile.NamedTemporaryFile(
                        prefix=f".{detail.name}.", suffix=".previous", dir=detail.parent, delete=False
                    ) as previous:
                        backup = Path(previous.name)
                    shutil.copy2(detail, backup)
                staged_detail.replace(detail)
                staged_summary.replace(summary)
            except BaseException as failure:
                # Only roll back between the two renames. An interrupt can
                # arrive just after either rename has already succeeded.
                if staged_detail.exists() or not staged_summary.exists():
                    if backup is not None:
                        backup.unlink(missing_ok=True)
                    raise
                try:
                    if backup is None:
                        detail.unlink(missing_ok=True)
                    else:
                        os.replace(backup, detail)
                except Exception as restore_failure:
                    if backup is not None:
                        raise OSError(
                            f"summary {summary} was not replaced ({failure!r}) and the "
                            f"previous detail could not be restored ({restore_failure}); "
                            f"previous detail CSV kept at {backup}") from failure
                    raise OSError(
                        f"summary {summary} was not replaced ({failure!r}) and the new "
                        f"detail {detail} could not be removed ({restore_failure})"
                    ) from failure
                raise
            if backup is not None:
                backup.unlink(missing_ok=True)


def _write_csv(path: Path, rows: list[dict[str, Any]]) -> None:
    if not rows:
        raise ValueError("spectral_fatigue cannot write empty results")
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
