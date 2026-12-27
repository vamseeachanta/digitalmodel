# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Durable workflow for synthetic mooring-rope service-life screening.

All numeric scalar inputs accept finite numbers or numeric strings convertible
by float(), subject to each field's positive or nonnegative constraint.
Booleans are rejected. Temperature is optional and permits negative values.
"""

from __future__ import annotations

import csv
import math
import os
import shutil
import sys
from decimal import Decimal
from fractions import Fraction
from pathlib import Path
from tempfile import TemporaryDirectory, mkstemp
from typing import Any

from digitalmodel.common.limits import within_limit
from digitalmodel.common.workflow_inputs import refuse_unknown_keys


REPO_ROOT = Path(__file__).resolve().parents[3]
METALLIC_MATERIALS = {"CHAIN", "STEEL-WIRE", "STEEL_WIRE", "WIRE"}
DEFAULT_SYNTHETIC_MATERIALS = {"POLYESTER"}
# A rope that names no fibre may be nylon or HMPE, so it needs its own models (#2744 item 4).
ESCALATED_SYNTHETIC_MATERIALS = {"NYLON", "HMPE", "SYNTHETIC"}
# Keys the router reads from the ``synthetic_rope_mooring_fatigue`` block; any
# other key, such as a misspelled ``creep_safety_factor``, is refused (#5415).
BLOCK_KEYS = (
    "design_life_years", "dff", "creep_safety_factor", "tn_curve", "creep",
    "min_tension", "lines", "output_dir",
)
LINE_KEYS = (
    "id", "name", "material", "MBL_kN", "mean_tension_kN", "min_tension_kN",
    "temperature_C", "tn_curve", "creep", "tension_range_bins",
)


def router(cfg: dict) -> dict:
    settings = cfg.get("synthetic_rope_mooring_fatigue") or {}
    refuse_unknown_keys("synthetic_rope_mooring_fatigue", settings, BLOCK_KEYS)
    design_life_years = _positive_float(
        settings,
        "design_life_years",
        "synthetic_rope_mooring_fatigue design_life_years",
    )
    # dff is the FATIGUE (T-N) safety factor — DNV-OS-E301 F702 specifies 60 for
    # polyester. Creep-rupture carries its own factor (the fatigue factor is
    # unusually large and must not be applied to the creep limit state).
    dff = _positive_float(settings, "dff", "synthetic_rope_mooring_fatigue dff")
    creep_safety_factor = _positive_float(
        settings,
        "creep_safety_factor",
        "synthetic_rope_mooring_fatigue creep_safety_factor",
    )
    for name, factor in (("dff", dff), ("creep_safety_factor", creep_safety_factor)):
        if factor < 1:
            raise ValueError(f"{name} must be at least 1")
    config_tn = _tn_curve(settings.get("tn_curve") or {}, "tn_curve")
    config_creep = _creep(settings.get("creep") or {}, "creep")
    min_tension = _min_tension(settings.get("min_tension") or {})

    rows: list[dict[str, Any]] = []
    summaries = []
    for i, line in enumerate(_lines(settings)):
        refuse_unknown_keys(f"lines[{i}]", line, LINE_KEYS)
        line_rows, summary = _evaluate_line(
            line,
            config_tn,
            config_creep,
            min_tension,
            design_life_years,
            dff,
            creep_safety_factor,
        )
        rows.extend(line_rows)
        summaries.append(summary)

    governing = min(summaries, key=lambda item: item["line_margin"])
    csv_path = _results_csv_path(cfg, settings)
    summary_path = _summary_csv_path(cfg, settings)
    _publish_csvs(csv_path, rows, summary_path, summaries)

    cfg["synthetic_rope_mooring_fatigue"] = _workflow_summary(
        design_life_years,
        dff,
        config_tn,
        config_creep,
        creep_safety_factor,
        min_tension,
        governing,
        summaries,
        csv_path,
        summary_path,
    )
    cfg["screening_status"] = cfg["synthetic_rope_mooring_fatigue"][
        "screening_status"
    ]
    return cfg


def _workflow_summary(
    design_life_years: float,
    dff: float,
    config_tn: dict[str, float],
    config_creep: dict[str, float],
    creep_safety_factor: float,
    min_tension: dict[str, float],
    governing: dict[str, Any],
    summaries: list[dict[str, Any]],
    csv_path: Path,
    summary_path: Path,
) -> dict[str, Any]:
    return {
        "design_life_years": design_life_years,
        "dff": dff,
        "tn_curve": config_tn,
        # Every model value used is echoed (#2744 item 2). ``tn_curve`` and
        # ``creep`` are the global models; each line's ``tn_curve_source`` and
        # ``creep_source`` say whether it used them or its own ("line").
        "creep_safety_factor": creep_safety_factor,
        "creep": config_creep,
        "min_ratio_allow": min_tension["min_ratio_allow"],
        "governing_line": governing["line_id"],
        "governing_mechanism": governing["governing_mechanism"],
        "governing_margin": governing["line_margin"],
        "screening_status": "pass"
        if all(summary["passes"] for summary in summaries)
        else "fail",
        "lines": summaries,
        "results_csv": _display_path(csv_path),
        "summary_csv": _display_path(summary_path),
    }


def _evaluate_line(
    line: dict[str, Any],
    config_tn: dict[str, float],
    config_creep: dict[str, float],
    min_tension: dict[str, float],
    design_life_years: float,
    dff: float,
    creep_safety_factor: float,
) -> tuple[list[dict[str, Any]], dict[str, Any]]:
    line_id, material, mbl, mean_tension, min_tension_kn, temperature = _line_inputs(line)
    lm = mean_tension / mbl
    tn = _tn_curve(line.get("tn_curve") or config_tn, f"{line_id} tn_curve")
    creep = _creep(line.get("creep") or config_creep, f"{line_id} creep")
    bins = _tension_bins(line, line_id)
    # The stated mean, not (mean / MBL) * MBL: the round trip can move an exact
    # boundary (MBL 22, mean 15 -> 14.999999999999998) and refuse a valid bin.
    _check_bins(line_id, bins, mbl, mean_tension, min_tension_kn)
    rows, total_damage = _fatigue_rows(
        line_id,
        material,
        temperature,
        bins,
        mbl,
        lm,
        tn,
    )
    summary = _line_summary(
        line_id,
        material,
        temperature,
        total_damage,
        lm,
        min_tension_kn / mbl,
        creep,
        min_tension,
        design_life_years,
        dff,
        creep_safety_factor,
    )
    summary["tn_curve_source"] = "line" if line.get("tn_curve") else "global"
    summary["creep_source"] = "line" if line.get("creep") else "global"
    return rows, summary


def _line_inputs(
    line: dict[str, Any],
) -> tuple[str, str, float, float, float, float | None]:
    line_id = str(line.get("id", line.get("name", "line")))
    material = _material(line)
    _validate_material_models(line, material)
    mbl = _positive_float(line, "MBL_kN", f"{line_id} MBL_kN")
    mean_tension = _positive_float(
        line,
        "mean_tension_kN",
        f"{line_id} mean_tension_kN",
    )
    min_tension_kn = _nonnegative_float(
        line,
        "min_tension_kN",
        f"{line_id} min_tension_kN",
    )
    temperature = line.get("temperature_C")
    if temperature is not None:
        temperature = _finite_float(line, "temperature_C", f"{line_id} temperature_C")
    _check_tension_order(line_id, mbl, mean_tension, min_tension_kn)
    return line_id, material, mbl, mean_tension, min_tension_kn, temperature


def _check_tension_order(
    line_id: str, mbl: float, mean_tension: float, min_tension_kn: float
) -> None:
    """Refuse tensions that cannot belong to one line: 0 <= min <= mean < MBL (#2744 item 3)."""
    if not mean_tension < mbl:
        raise ValueError(
            f"{line_id} mean_tension_kN ({mean_tension:g}) must be below MBL_kN ({mbl:g})"
        )
    if min_tension_kn > mean_tension:
        raise ValueError(
            f"{line_id} min_tension_kN ({min_tension_kn:g}) must not exceed "
            f"mean_tension_kN ({mean_tension:g})"
        )


def _stated(value: float) -> Fraction:
    """The decimal value as written in the input (shortest float repr), as an exact fraction."""
    return Fraction(Decimal(repr(float(value))))


def _check_bins(
    line_id: str,
    bins: list[dict[str, float]],
    mbl: float,
    mean_tension: float,
    min_tension_kn: float,
) -> None:
    """Refuse a bin whose range, trough or peak cannot belong to the line.

    Each bin is taken as symmetric about the mean tension: trough
    ``mean - range/2`` and peak ``mean + range/2``.  A range above MBL, a trough
    below the stated minimum tension, or a peak above MBL is refused.

    The limits are inclusive and compared exactly, as fractions of the stated
    decimal values (#5740 review; a 28-digit Decimal rounded 3000 - 1e-26 back
    to 3000, #2744): in binary floating point 500.2 - 500 is
    0.19999999999998863, below a half-range of 0.2, and 100.2 + 0.4 is
    100.60000000000001, above an MBL of 100.6, so both exact boundaries were
    refused.  No tolerance is applied, so a range larger by a factor of
    1 + 1e-12 is still refused.
    """
    mbl_d = _stated(mbl)
    mean_d = _stated(mean_tension)
    min_d = _stated(min_tension_kn)
    for index, item in enumerate(bins):
        rng = item["tension_range_kN"]
        half_d = _stated(rng) / 2
        if _stated(rng) > mbl_d:
            raise ValueError(
                f"{line_id} tension_range_kN bin {index} ({rng:g}) exceeds MBL_kN ({mbl:g})"
            )
        if half_d > mean_d - min_d:
            raise ValueError(
                f"{line_id} tension_range_kN bin {index} ({rng:g}): half the range exceeds "
                f"mean_tension_kN - min_tension_kN ({float(mean_d - min_d):g}); "
                "the trough would lie below the stated minimum tension"
            )
        if mean_d + half_d > mbl_d:
            raise ValueError(
                f"{line_id} tension_range_kN bin {index} ({rng:g}): the peak "
                f"mean_tension_kN + range/2 ({float(mean_d + half_d)!r}) exceeds "
                f"MBL_kN ({mbl:g})"
            )


def _fatigue_rows(
    line_id: str,
    material: str,
    temperature: float | None,
    bins: list[dict[str, float]],
    mbl: float,
    lm: float,
    tn: dict[str, float],
) -> tuple[list[dict[str, Any]], float]:
    a_eff = tn["intercept"] * math.exp(-tn["mean_load_knockdown"] * lm)
    rows = []
    total_damage = 0.0
    for index, item in enumerate(bins):
        normalised_range = item["tension_range_kN"] / mbl
        # A subnormal ratio has lost its digits: 7e-300 / 1e24 is stored as
        # 2^-1074 = 4.94e-324, and a failing bin passed (#2744 review point 2).
        if normalised_range < sys.float_info.min:
            raise ValueError(
                f"{line_id} tension_range_kN bin {index} "
                f"({item['tension_range_kN']:g}): the normalised range / MBL "
                f"({normalised_range!r}) is below the normal float range"
            )
        allowable_cycles = a_eff * normalised_range ** (-tn["slope"])
        damage = item["n_cycles"] / allowable_cycles
        total_damage += damage
        rows.append(
            {
                "line_id": line_id,
                "material": material,
                "temperature_C": temperature,
                "bin_index": index,
                "tension_range_kN": item["tension_range_kN"],
                "normalised_range": normalised_range,
                "n_cycles": item["n_cycles"],
                "allowable_cycles": allowable_cycles,
                "damage": damage,
            }
        )

    if not math.isfinite(total_damage) or total_damage <= 0.0:
        raise ValueError(f"{line_id} total_damage must be finite and positive")
    return rows, total_damage


def _line_summary(
    line_id: str,
    material: str,
    temperature: float | None,
    total_damage: float,
    lm: float,
    min_ratio: float,
    creep: dict[str, float],
    min_tension: dict[str, float],
    design_life_years: float,
    dff: float,
    creep_safety_factor: float,
) -> dict[str, Any]:
    fatigue_life_years = design_life_years / total_damage
    fatigue_required_years = design_life_years * dff
    fatigue_margin = fatigue_life_years / fatigue_required_years
    creep_life_years = creep["reference_life_years"] * 10 ** (
        (creep["load_ratio_ref"] - lm) * creep["decades_per_load_ratio"]
    )
    creep_required_years = design_life_years * creep_safety_factor
    creep_margin = creep_life_years / creep_required_years
    compression_margin = min_ratio / min_tension["min_ratio_allow"]
    margins = {
        "fatigue": fatigue_margin,
        "creep": creep_margin,
        "compression": compression_margin,
    }
    governing_mechanism = min(margins, key=margins.get)
    line_pass = (
        within_limit(1.0, fatigue_margin)
        and within_limit(1.0, creep_margin)
        and within_limit(1.0, compression_margin)
    )
    summary = {
        "line_id": line_id,
        "material": material,
        "temperature_C": temperature,
        "total_damage": total_damage,
        "fatigue_life_years": fatigue_life_years,
        "fatigue_margin": fatigue_margin,
        "creep_life_years": creep_life_years,
        "creep_margin": creep_margin,
        "min_tension_ratio": min_ratio,
        "compression_margin": compression_margin,
        "governing_mechanism": governing_mechanism,
        "line_margin": margins[governing_mechanism],
        "passes": line_pass,
    }
    return summary


def _material(line: dict[str, Any]) -> str:
    if line.get("material") is None:
        raise ValueError("synthetic_rope_mooring_fatigue material is required")
    material = str(line["material"]).strip().upper().replace(" ", "-")
    if material in METALLIC_MATERIALS:
        raise ValueError(
            "synthetic_rope_mooring_fatigue metallic lines use "
            "digitalmodel:mooring-fatigue"
        )
    if material in DEFAULT_SYNTHETIC_MATERIALS | ESCALATED_SYNTHETIC_MATERIALS:
        return material
    raise ValueError(f"synthetic_rope_mooring_fatigue unsupported material: {material}")


def _validate_material_models(line: dict[str, Any], material: str) -> None:
    if material == "NYLON" and not line.get("tn_curve"):
        raise ValueError(_material_model_error(material))
    if material in ("HMPE", "SYNTHETIC") and (
        not line.get("tn_curve") or not line.get("creep")
    ):
        raise ValueError(_material_model_error(material))


def _material_model_error(material: str) -> str:
    return (
        f"synthetic_rope_mooring_fatigue {material} requires a material-specific "
        "T-N curve (and creep model for HMPE or an unnamed SYNTHETIC fibre); "
        "escalate -- no validated default"
    )


def _lines(settings: dict[str, Any]) -> list[dict[str, Any]]:
    lines = settings.get("lines")
    if not isinstance(lines, list) or not lines:
        raise ValueError(
            "synthetic_rope_mooring_fatigue lines must be a non-empty list"
        )
    return lines


def _tension_bins(line: dict[str, Any], line_id: str) -> list[dict[str, float]]:
    bins = line.get("tension_range_bins")
    if not isinstance(bins, list) or not bins:
        raise ValueError(f"{line_id} tension_range_bins must be a non-empty list")
    return [
        {
            "tension_range_kN": _positive_float(
                item,
                "tension_range_kN",
                f"{line_id} tension_range_kN",
            ),
            "n_cycles": _positive_float(item, "n_cycles", f"{line_id} n_cycles"),
        }
        for item in bins
    ]


def _tn_curve(source: dict[str, Any], label: str) -> dict[str, float]:
    return {
        "intercept": _positive_float(source, "intercept", f"{label}.intercept"),
        "slope": _positive_float(source, "slope", f"{label}.slope"),
        "mean_load_knockdown": _nonnegative_float(
            source,
            "mean_load_knockdown",
            f"{label}.mean_load_knockdown",
        ),
    }


def _creep(source: dict[str, Any], label: str) -> dict[str, float]:
    return {
        "reference_life_years": _positive_float(
            source,
            "reference_life_years",
            f"{label}.reference_life_years",
        ),
        "load_ratio_ref": _positive_float(
            source,
            "load_ratio_ref",
            f"{label}.load_ratio_ref",
        ),
        "decades_per_load_ratio": _positive_float(
            source,
            "decades_per_load_ratio",
            f"{label}.decades_per_load_ratio",
        ),
    }


def _min_tension(source: dict[str, Any]) -> dict[str, float]:
    return {
        "min_ratio_allow": _positive_float(
            source,
            "min_ratio_allow",
            "min_tension.min_ratio_allow",
        )
    }


def _finite_float(source: dict[str, Any], name: str, label: str) -> float:
    """Convert a scalar while preserving field context for invalid inputs."""
    value = source.get(name)
    if value is None:
        raise ValueError(f"synthetic_rope_mooring_fatigue {label} is required")
    error = f"synthetic_rope_mooring_fatigue {label} must be a finite number"
    # Booleans represent flags, even though float() accepts them as magnitudes.
    if isinstance(value, bool):
        raise ValueError(error)
    try:
        value = float(value)
    except (TypeError, ValueError, OverflowError) as exc:
        raise ValueError(error) from exc
    # Python 3.11 Library Reference (2022), math.isfinite: excludes NaN and
    # both infinities. https://docs.python.org/3.11/library/math.html#math.isfinite
    if not math.isfinite(value):
        raise ValueError(error)
    return value


def _positive_float(source: dict[str, Any], name: str, label: str) -> float:
    value = _finite_float(source, name, label)
    if value <= 0.0:
        raise ValueError(f"synthetic_rope_mooring_fatigue {label} must be positive")
    if name in ("load_ratio_ref", "min_ratio_allow") and value > 1:
        raise ValueError(f"{label} must be a fraction at most 1")
    return value


def _nonnegative_float(source: dict[str, Any], name: str, label: str) -> float:
    value = _finite_float(source, name, label)
    if value < 0.0:
        raise ValueError(
            f"synthetic_rope_mooring_fatigue {label} must be non-negative"
        )
    return value


def _results_csv_path(cfg: dict, settings: dict[str, Any]) -> Path:
    return _output_dir(cfg, settings) / (
        f"{_input_stem(cfg)}_synthetic_rope_mooring_fatigue.csv"
    )


def _summary_csv_path(cfg: dict, settings: dict[str, Any]) -> Path:
    return _output_dir(cfg, settings) / (
        f"{_input_stem(cfg)}_synthetic_rope_mooring_fatigue_summary.csv"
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
    return str(cfg.get("basename", "synthetic_rope_mooring_fatigue"))


def _publish_csvs(detail: Path, rows: list[dict], summary: Path, summaries: list[dict]) -> None:
    """Stage both tables and undo the first replacement if the second fails."""
    detail.parent.mkdir(parents=True, exist_ok=True)
    with TemporaryDirectory(dir=detail.parent) as staging:
        staged = Path(staging)
        _write_csv(staged / detail.name, rows)
        _write_csv(staged / summary.name, summaries)
        backup = staged / "previous"
        if detail.exists():
            shutil.copy2(detail, backup)
        (staged / detail.name).replace(detail)
        try:
            (staged / summary.name).replace(summary)
        except OSError as publish_error:
            try:
                if backup.exists():
                    backup.replace(detail)
                else:
                    detail.unlink()
            except OSError as restore_error:
                # The staging folder is removed on exit; keep the only copy of
                # the previous detail table beside it and name it.
                kept = _keep_backup(backup, detail) if backup.exists() else None
                where = (f"the previous detail table is kept at {kept}" if kept
                         else "no previous detail table existed")
                raise OSError(
                    f"synthetic_rope_mooring_fatigue could not publish {summary} "
                    f"({publish_error}) nor restore {detail} ({restore_error}); "
                    f"{detail} holds the new detail table and {where}"
                ) from publish_error
            raise


def _keep_backup(backup: Path, detail: Path) -> Path:
    """Move (or, failing that, copy) ``backup`` to a new file beside ``detail``."""
    fd, name = mkstemp(prefix=f"{detail.name}.previous-", suffix=".csv", dir=detail.parent)
    os.close(fd)
    kept = Path(name)
    try:
        backup.replace(kept)
    except OSError:
        shutil.copy2(backup, kept)
    return kept


def _write_csv(path: Path, rows: list[dict[str, Any]]) -> None:
    if not rows:
        raise ValueError("synthetic_rope_mooring_fatigue cannot write empty results")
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
