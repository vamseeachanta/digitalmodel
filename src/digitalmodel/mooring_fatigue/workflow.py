"""Durable workflow for metallic mooring-line fatigue screening.

Chain and wire rope use the component curves in :mod:`.curves`
(DNVGL-OS-E301 or API RP 2SK). At 65 MPa in seawater with cathodic
protection, welded class D predicts about 16 times the studless chain life.
A welded-detail override requires a reason, repeated in the result.
"""

from __future__ import annotations

import csv
import math
from dataclasses import dataclass
from pathlib import Path
from typing import Any

import numpy as np
import pandas as pd

from digitalmodel.fatigue.damage import miner_damage
from digitalmodel.fatigue.rainflow import rainflow_count
from digitalmodel.fatigue.sn_curves import get_sn_curve
from digitalmodel.mooring_fatigue.curves import (
    CHAIN,
    MOORING_CURVES,
    STRESS_RANGE,
    TENSION_RATIO,
    orq_breaking_strength_kN,
)
from digitalmodel.common import validate
from digitalmodel.riser_fatigue.validation import finite_number
from digitalmodel.common.limits import within_limit
from digitalmodel.common.workflow_inputs import refuse_unknown_keys


REPO_ROOT = Path(__file__).resolve().parents[3]
SUPPORTED_MATERIALS = {"CHAIN", "STEEL-WIRE", "STEEL_WIRE"}
LOAD_ROUTES = (
    "stress_range_bins",
    "tension_range_bins",
    "stress_history_MPa",
    "tension_history_kN",
)
STRESS_ROUTES = ("stress_range_bins", "stress_history_MPa")
SYNTHETIC_MATERIALS = {"SYNTHETIC", "SYNTHETIC-ROPE", "POLYESTER", "NYLON", "HMPE"}
# Keys the router reads from the ``mooring_fatigue`` block; any other key, such
# as a misspelled ``dff``, is refused (#5415).
BLOCK_KEYS = ("design_life_years", "dff", "lines", "sn_curve", "output_dir")


@dataclass(frozen=True)
class _LineCurve:
    """One line's curve, the basis to report, and how kN becomes its variable."""

    sn_curve: Any
    basis: dict[str, Any]
    load_variable: str = STRESS_RANGE
    reference_strength_kN: float | None = None


def router(cfg: dict) -> dict:
    settings = cfg.get("mooring_fatigue") or {}
    refuse_unknown_keys("mooring_fatigue", settings, BLOCK_KEYS)
    design_life_years = _positive_float(settings, "design_life_years")
    dff = _positive_float(settings, "dff")
    if dff < 1:
        raise ValueError("mooring_fatigue dff must be at least 1")

    rows: list[dict[str, Any]] = []
    summaries = []
    for line in _lines(settings):
        curve = _line_curve(line, settings)
        line_rows, summary = _evaluate_line(line, curve, design_life_years, dff)
        rows.extend(line_rows)
        summaries.append(summary)

    governing = max(summaries, key=lambda item: item["total_damage"])
    csv_path = _results_csv_path(cfg, settings)
    summary_path = _summary_csv_path(cfg, settings)
    _write_csv(csv_path, rows)
    _write_csv(summary_path, summaries)

    cfg["mooring_fatigue"] = {
        "design_life_years": design_life_years,
        "dff": dff,
        # Curve of the governing line; each line summary carries its own.
        "sn_curve": {key: governing[key] for key in CURVE_KEYS},
        "warnings": _warnings(summaries),
        "governing_line": governing["line_id"],
        "governing_damage": governing["total_damage"],
        "governing_fatigue_life_years": governing["fatigue_life_years"],
        "governing_dff_margin": governing["dff_margin"],
        # Top-level pass/fail (governing line is worst-case): drives the
        # report template's mitigation-on-fail section.
        "screening_status": "pass" if within_limit(1.0, governing["dff_margin"]) else "fail",
        "lines": summaries,
        "results_csv": _display_path(csv_path),
        "summary_csv": _display_path(summary_path),
    }
    return cfg


def _evaluate_line(
    line: dict[str, Any],
    curve: _LineCurve,
    design_life_years: float,
    dff: float,
) -> tuple[list[dict[str, Any]], dict[str, Any]]:
    line_id = str(line.get("id", line.get("name", "line")))
    material = _material(line)
    bins = _load_bins(line, curve)
    damage_df = miner_damage(pd.DataFrame(bins), curve.sn_curve)
    total_damage = float(damage_df.attrs["total_damage"])
    fatigue_life = _fatigue_life_years(design_life_years, total_damage)
    required_life = design_life_years * dff
    dff_margin = _safe_divide(fatigue_life, required_life)
    rows = _damage_rows(line_id, material, bins, damage_df, curve)
    summary = {
        "line_id": line_id,
        "material": material,
        "total_damage": total_damage,
        "fatigue_life_years": fatigue_life,
        "required_life_years": required_life,
        "dff_margin": dff_margin,
        "passes_dff": within_limit(1.0, dff_margin),
        **curve.basis,
    }
    return rows, summary


def _load_bins(line: dict[str, Any], curve: _LineCurve) -> list[dict[str, float]]:
    """Cycle bins in the curve's own load variable.

    ``miner_damage`` reads that variable from a column it names
    ``stress_range``; for an API RP 2SK curve the column holds a tension ratio.
    """
    supplied = [route for route in LOAD_ROUTES if line.get(route) is not None]
    if len(supplied) > 1:
        raise ValueError(
            "mooring_fatigue line must use one load input, got " + ", ".join(supplied)
        )
    if not supplied:
        raise ValueError("mooring_fatigue line requires stress/tension bins or history")
    route = supplied[0]
    if route in STRESS_ROUTES and curve.load_variable != STRESS_RANGE:
        raise ValueError(
            f"mooring_fatigue {curve.basis['curve']} is a tension-ratio curve; "
            "give tension_range_bins or tension_history_kN"
        )
    if route == "stress_range_bins":
        bins = [_stress_bin_from_stress(item) for item in line[route]]
    elif route == "stress_history_MPa":
        bins = _history_bins(line[route], line)
    else:
        per_kN = _load_per_kN(line, curve)
        strength = curve.reference_strength_kN if _material(line) != CHAIN else None
        if route == "tension_range_bins":
            bins = [_load_bin_from_tension(item, per_kN) for item in line[route]]
            if strength is not None and any(b["tension_range_kN"] >= strength for b in bins):
                raise ValueError("tension range must be below breaking_strength_kN")
        else:
            bins = _history_bins(line[route], line, per_kN, strength)
    return _require_bins(bins)


def _load_per_kN(line: dict[str, Any], curve: _LineCurve) -> float:
    if curve.load_variable == TENSION_RATIO:
        return 1.0 / curve.reference_strength_kN
    return 1000.0 / _line_area_mm2(line)


def _load_bin_from_tension(item: dict[str, Any], per_kN: float) -> dict[str, float]:
    tension_range_kN = _first_float(
        item,
        ("tension_range_kN", "range_kN", "range", "tension_range"),
        "tension_range_kN",
    )
    return {
        "stress_range": tension_range_kN * per_kN,
        "cycles": _cycles(item),
        "tension_range_kN": tension_range_kN,
    }


def _stress_bin_from_stress(item: dict[str, Any]) -> dict[str, float]:
    stress_range = _first_float(
        item,
        ("stress_range_MPa", "stress_range_mpa", "stress_range", "range"),
        "stress_range_MPa",
    )
    return {
        "stress_range": stress_range,
        "cycles": _cycles(item),
        "tension_range_kN": math.nan,
    }


def _history_bins(values, line, scale=1.0, strength=None) -> list[dict[str, float]]:
    raw = np.asarray(values, dtype=object)
    if raw.ndim != 1 or raw.size < 2:
        raise ValueError("mooring_fatigue history needs at least two samples")
    try:
        samples = np.array([validate.finite("mooring_fatigue history samples", x) for x in raw])
    except TypeError as exc:
        raise ValueError(str(exc)) from exc
    if strength is not None and (samples.min() < 0 or samples.max() >= strength):
        raise ValueError("wire tension must be non-negative and below breaking_strength_kN")
    repeats = _first_float(line, ("n_repeats", "n_histories"), "n_repeats")
    _bin_count(line.get("n_bins", 20))  # legacy input, no rounding of counted ranges
    if np.all(samples == samples[0]):
        return [{"stress_range": 0.0, "cycles": 0.0, "tension_range_kN": math.nan}]

    # The first block includes the two free ends. Each additional block
    # inserts a closed peak-to-peak record, including the last-to-first join.
    # Count that record once, even for millions of repeats.
    counts = rainflow_count(samples).groupby("stress_range")["cycles"].sum()
    if repeats > 1:
        peak = int(samples.argmax())
        period = np.concatenate((samples[peak:], samples[:peak + 1]))
        extra = rainflow_count(period).groupby("stress_range")["cycles"].sum()
        counts = counts.add(extra * (repeats - 1), fill_value=0.0)
    else:
        counts *= repeats
    return [
        {"stress_range": load * scale, "cycles": count, "tension_range_kN": math.nan}
        for load, count in counts.items()
    ]


def _bin_count(value: Any) -> int:
    """Validate the legacy histogram setting for existing callers."""
    if isinstance(value, (bool, np.bool_)):
        raise ValueError("mooring_fatigue n_bins must be a positive whole number")
    try:
        number = float(value)
    except (TypeError, ValueError):
        raise ValueError("mooring_fatigue n_bins must be a positive whole number") from None
    if not math.isfinite(number) or number < 1 or number != int(number):
        raise ValueError("mooring_fatigue n_bins must be a positive whole number")
    return int(number)


def _damage_rows(
    line_id: str,
    material: str,
    bins: list[dict[str, float]],
    damage_df: pd.DataFrame,
    curve: _LineCurve,
) -> list[dict[str, Any]]:
    rows = []
    for index, row in damage_df.iterrows():
        load = float(row["stress_range"])
        rows.append(
            {
                "line_id": line_id,
                "material": material,
                "bin_index": int(index),
                "tension_range_kN": bins[index]["tension_range_kN"],
                STRESS_RANGE: load if curve.load_variable == STRESS_RANGE else math.nan,
                TENSION_RATIO: load if curve.load_variable == TENSION_RATIO else math.nan,
                "cycles": float(row["cycles"]),
                "allowable_cycles": float(row["allowable_cycles"]),
                "damage": float(row["damage"]),
            }
        )
    return rows


def _material(line: dict[str, Any]) -> str:
    material = _required_text(line, "material").upper().replace(" ", "-")
    if material in SYNTHETIC_MATERIALS:
        raise ValueError("mooring_fatigue synthetic ropes are out of scope")
    if material not in SUPPORTED_MATERIALS:
        raise ValueError(f"mooring_fatigue unsupported material: {material}")
    return "STEEL-WIRE" if material == "STEEL_WIRE" else material


CURVE_KEYS = (
    "curve", "environment", "standard", "edition", "clause",
    "reference_strength_kN", "mean_load_ratio", "welded_detail_override",
)


def _line_curve(line: dict[str, Any], settings: dict[str, Any]) -> _LineCurve:
    """Resolve a line's curve; a line's own ``sn_curve`` replaces the shared one."""
    given = line.get("sn_curve")
    given = settings.get("sn_curve") if given is None else given
    if not isinstance(given, dict):
        raise ValueError("mooring_fatigue sn_curve requires curve and environment")
    name = _required_text(given, "curve")
    material = _material(line)
    if name in MOORING_CURVES:
        return _mooring_line_curve(line, given, name, material)
    environment = _required_text(given, "environment")
    sn_curve = get_sn_curve(name, environment)
    if given.get("welded_detail_override") is None:
        raise ValueError(
            f"mooring_fatigue curve {name} is a DNV-RP-C203 welded-detail class, "
            f"which is not valid for {material}. At 65 MPa in seawater with cathodic "
            "protection, class D predicts about 16 times the studless chain life. "
            f"Use one of {_curves_for(material)}, or state in "
            "sn_curve.welded_detail_override why the class applies"
        )
    return _LineCurve(sn_curve, _basis(
        curve=name, environment=environment, standard="DNV-RP-C203", edition="2011-10",
        clause="Table 2-3" if environment == "free_corrosion" else
        "Table 2-2" if environment == "seawater_cp" else "Table 2-1",
        welded_detail_override=_required_text(given, "welded_detail_override"),
    ))


def _mooring_line_curve(
    line: dict[str, Any], given: dict[str, Any], name: str, material: str
) -> _LineCurve:
    curve = MOORING_CURVES[name]
    if curve.material != material:
        raise ValueError(
            f"mooring_fatigue curve {name} is for {curve.material}, not {material}; "
            f"use one of {_curves_for(material)}"
        )
    if given.get("environment") not in (None, curve.environment):
        raise ValueError(
            f"mooring_fatigue curve {name} applies to environment {curve.environment}"
        )
    strength = mean_load = None
    if curve.load_variable == TENSION_RATIO:
        strength = _reference_strength_kN(line, material)
    if curve.log_k_mean_load is not None:
        mean_load = _first_float(line, ("mean_load_ratio",), "mean_load_ratio")
        if mean_load >= 1.0:
            raise ValueError("mooring_fatigue mean_load_ratio must be below 1")
        curve = curve.at_mean_load(mean_load)
    return _LineCurve(
        curve,
        _basis(
            curve=name, environment=curve.environment, standard=curve.standard,
            edition=curve.edition, clause=curve.clause,
            reference_strength_kN=strength, mean_load_ratio=mean_load,
        ),
        curve.load_variable,
        strength,
    )


def _reference_strength_kN(line: dict[str, Any], material: str) -> float:
    """Strength that API RP 2SK normalises by: ORQ for chain, the rope's for wire.

    A chain's own breaking strength is refused: for R4 it makes life 2.2 times
    too long.
    """
    if material != CHAIN:
        return _first_float(line, ("breaking_strength_kN",), "breaking_strength_kN")
    supplied = [key for key in ("orq_breaking_strength_kN", "diameter_mm")
                if line.get(key) is not None]
    if len(supplied) != 1:
        raise ValueError(
            "mooring_fatigue API-RP-2SK chain curves need exactly one of "
            "orq_breaking_strength_kN or diameter_mm"
        )
    value = _first_float(line, (supplied[0],), supplied[0])
    return orq_breaking_strength_kN(value) if supplied[0] == "diameter_mm" else value


def _basis(**given: Any) -> dict[str, Any]:
    return {key: given.get(key) for key in CURVE_KEYS}


def _curves_for(material: str) -> str:
    return ", ".join(c.curve_id for c in MOORING_CURVES.values() if c.material == material)


def _warnings(summaries: list[dict[str, Any]]) -> list[str]:
    return [
        f"{item['line_id']}: {item['material']} checked on DNV-RP-C203 welded-detail "
        f"class {item['curve']}, not a mooring curve. Stated reason: "
        f"{item['welded_detail_override']}"
        for item in summaries
        if item["welded_detail_override"] is not None
    ]


def _required_text(source: dict[str, Any], name: str) -> str:
    value = source.get(name)
    if not isinstance(value, str) or not value.strip():
        raise ValueError(f"mooring_fatigue {name} is required")
    return value.strip()


def _lines(settings: dict[str, Any]) -> list[dict[str, Any]]:
    lines = settings.get("lines")
    if not isinstance(lines, list) or not lines:
        raise ValueError("mooring_fatigue lines must be a non-empty list")
    return lines


def _line_area_mm2(line: dict[str, Any]) -> float:
    return _first_float(line, ("area_mm2", "cross_section_area_mm2"), "area_mm2")


def _cycles(item: dict[str, Any]) -> float:
    return _first_float(item, ("n_cycles", "cycles", "count"), "n_cycles")


def _require_bins(bins: list[dict[str, float]]) -> list[dict[str, float]]:
    if not bins:
        raise ValueError("mooring_fatigue line must contain at least one cycle bin")
    return bins


def _positive_float(settings: dict[str, Any], name: str) -> float:
    value = settings.get(name)
    if value is None:
        raise ValueError(f"mooring_fatigue {name} is required")
    return finite_number(value, f"mooring_fatigue {name}")


def _first_float(source: dict[str, Any], aliases: tuple[str, ...], label: str) -> float:
    supplied = [alias for alias in aliases if source.get(alias) is not None]
    if not supplied:
        raise ValueError(f"mooring_fatigue {label} is required")
    if len(supplied) > 1:
        raise ValueError(
            f"mooring_fatigue {label} is given more than once: " + ", ".join(supplied)
        )
    return finite_number(source[supplied[0]], f"mooring_fatigue {label}")


def _fatigue_life_years(design_life_years: float, damage: float) -> float:
    if damage <= 0.0:
        return float("inf")
    return design_life_years / damage


def _safe_divide(numerator: float, denominator: float) -> float:
    if math.isinf(numerator):
        return float("inf")
    return numerator / denominator


def _results_csv_path(cfg: dict, settings: dict[str, Any]) -> Path:
    return _output_dir(cfg, settings) / f"{_input_stem(cfg)}_mooring_fatigue.csv"


def _summary_csv_path(cfg: dict, settings: dict[str, Any]) -> Path:
    return _output_dir(cfg, settings) / f"{_input_stem(cfg)}_mooring_fatigue_summary.csv"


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
    return str(cfg.get("basename", "mooring_fatigue"))


def _write_csv(path: Path, rows: list[dict[str, Any]]) -> None:
    if not rows:
        raise ValueError("mooring_fatigue cannot write empty results")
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
