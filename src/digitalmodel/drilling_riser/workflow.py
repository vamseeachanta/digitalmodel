"""UV-workflow router for drilling riser stack-up calculations."""

from __future__ import annotations

import csv
from tempfile import NamedTemporaryFile
from pathlib import Path
from typing import Any

from digitalmodel.common import validate as _v
from digitalmodel.drilling_riser.stackup import (
    F_BT_DEFAULT,
    F_WT_DEFAULT,
    SAFETY_FACTOR_BARLOW,
    SAFETY_FACTOR_TENSION,
    effective_tension,
    minimum_slip_ring_tension,
    wall_thickness_required,
)


REPO_ROOT = Path(__file__).resolve().parents[3]
SLIP_RING_FIELDS = (
    "buoyancy_uplift_kn",
    "internal_area_m2",
    "mud_density_kn_m3",
    "mud_column_m",
    "seawater_density_kn_m3",
    "seawater_column_m",
)


def router(cfg: dict) -> dict:
    """Write a profile for finite real stack-up inputs and increasing depth fractions.

    Gross weight and design pressure are nonnegative, OD and yield strength
    positive, and dynamic and Barlow factors at least one. The slip-ring
    calculation can give a signed net load. The larger of the dynamic load
    and the slip-ring minimum sets the top tension, floored at zero when
    both are negative (a net-buoyant string).
    """
    settings = cfg.get("riser_stackup") or {}
    submerged_weight_kn = _v.non_negative("submerged_weight_kn", settings.get("submerged_weight_kn"))
    dynamic_factor = _optional_float(
        settings,
        "dynamic_factor",
        SAFETY_FACTOR_TENSION,
        aliases=("top_tension_safety_factor",),
    )
    if dynamic_factor < 1:
        raise ValueError("dynamic_factor must be at least 1")
    loads = _optional_slip_ring_tension(settings, submerged_weight_kn)
    weight, minimum = loads if loads is not None else (submerged_weight_kn, 0.0)
    top_tension_kn = max(weight * dynamic_factor, minimum, 0.0)
    wall_thickness_mm = wall_thickness_required(
        od_mm=_required_float(settings, "od_mm"),
        design_pressure_mpa=_required_float(settings, "design_pressure_mpa"),
        smys_mpa=_required_float(settings, "smys_mpa"),
        safety_factor=_optional_float(
            settings,
            "barlow_safety_factor",
            SAFETY_FACTOR_BARLOW,
            aliases=("wall_safety_factor", "safety_factor_barlow"),
        ),
    )

    depth_factors = _depth_factors(settings)
    profile = [
        (depth_factor, effective_tension(top_tension_kn, weight, depth_factor))
        for depth_factor in depth_factors
    ]
    csv_path = _profile_csv_path(cfg, settings)
    _write_profile_csv(csv_path, profile)

    summary = {
        "submerged_weight_kn": submerged_weight_kn,
        "top_tension_required_kn": top_tension_kn,
        "wall_thickness_required_mm": wall_thickness_mm,
        "points": len(profile),
        "profile_csv": _display_path(csv_path),
    }
    if loads is not None:
        summary["min_slip_ring_tension_kn"] = minimum

    cfg["riser_stackup"] = summary
    return cfg


def _depth_factors(settings: dict) -> list[float]:
    """Read increasing real fractions in [0, 1] or a grid with at least two points."""
    grid = settings.get("depth_factors", settings.get("depth_grid"))
    if isinstance(grid, dict):
        start = _v.in_range("depth_grid.start", grid.get("start"), 0, 1)
        stop = _v.in_range("depth_grid.stop", grid.get("stop"), 0, 1)
        count = _v.positive("depth_grid.num", grid.get("num"))
        if count < 2 or not count.is_integer():
            raise ValueError("riser_stackup depth_grid.num must be an integer of at least 2")
        num = int(count)
        step = (stop - start) / (num - 1)
        depth_factors = [start + index * step for index in range(num)]
    elif isinstance(grid, list):
        factors = _v.finite_values("depth_factors", grid)
        if factors.ndim != 1:
            raise ValueError("riser_stackup depth_factors must be one-dimensional")
        depth_factors = factors.tolist()
    else:
        raise ValueError("riser_stackup requires depth_factors as a list or mapping")

    if not depth_factors:
        raise ValueError("riser_stackup depth_factors must not be empty")
    if any(value < 0.0 or value > 1.0 for value in depth_factors):
        raise ValueError("riser_stackup depth_factors must be between 0 and 1")
    if any(
        depth_factors[index] <= depth_factors[index - 1]
        for index in range(1, len(depth_factors))
    ):
        raise ValueError("riser_stackup depth_factors must be strictly increasing")
    return depth_factors


def _optional_slip_ring_tension(
    settings: dict[str, Any], submerged_weight_kn: float
) -> tuple[float, float] | None:
    """Return signed net load and minimum in kN for a complete slip-ring case.

    Weight, lift, area, fluid densities, column heights and buoyancy factor
    are finite nonnegative reals. The weight factor is finite and positive.
    """
    submerged_weight_kn = _v.non_negative("submerged_weight_kn", submerged_weight_kn)
    if not any(name in settings for name in (*SLIP_RING_FIELDS, "f_wt", "f_bt")):
        return None

    missing = [name for name in SLIP_RING_FIELDS if settings.get(name) is None]
    if missing:
        joined = ", ".join(missing)
        raise ValueError(f"riser_stackup slip-ring inputs missing: {joined}")

    inputs = {name: _required_float(settings, name) for name in SLIP_RING_FIELDS}
    inputs["submerged_weight_kn"] = submerged_weight_kn
    weight = minimum_slip_ring_tension(**inputs, f_wt=1, f_bt=1)
    minimum = minimum_slip_ring_tension(
        **inputs,
        f_wt=_optional_float(settings, "f_wt", F_WT_DEFAULT),
        f_bt=_optional_float(settings, "f_bt", F_BT_DEFAULT),
    )
    return _v.finite("net load", weight), _v.finite("slip-ring minimum", minimum)


def _profile_csv_path(cfg: dict, settings: dict) -> Path:
    cfg_dir = _config_dir(cfg)
    output_dir = Path(settings.get("output_dir", "results"))
    if not output_dir.is_absolute():
        output_dir = cfg_dir / output_dir
    stem = _input_stem(cfg)
    return output_dir / f"{stem}_riser_stackup.csv"


def _config_dir(cfg: dict) -> Path:
    if cfg.get("_config_dir_path"):
        return Path(cfg["_config_dir_path"])
    if cfg.get("_config_file_path"):
        return Path(cfg["_config_file_path"]).parent
    return Path.cwd()


def _input_stem(cfg: dict) -> str:
    if cfg.get("_config_file_path"):
        return Path(cfg["_config_file_path"]).stem
    return str(cfg.get("basename", "riser_stackup"))


def _write_profile_csv(path: Path, profile: list[tuple[float, float]]) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    stream = NamedTemporaryFile(
        "w", encoding="utf-8", dir=path.parent, newline="", delete=False
    )
    temp = Path(stream.name)
    try:
        with stream:
            writer = csv.writer(stream)
            writer.writerow(["depth_factor", "effective_tension_kn"])
            writer.writerows(profile)
        temp.replace(path)
    finally:
        temp.unlink(missing_ok=True)


def _required_float(settings: dict[str, Any], name: str) -> float:
    """Read a required finite real setting by name."""
    value = settings.get(name)
    if value is None:
        raise ValueError(f"riser_stackup {name} is required")
    return _v.finite(name, value)


def _optional_float(
    settings: dict[str, Any],
    name: str,
    default: float,
    aliases: tuple[str, ...] = (),
) -> float:
    """Read a finite real setting or alias, defaulting only when absent."""
    for key in (name, *aliases):
        if key in settings:
            return _v.finite(key, settings[key])
    return _v.finite(name, default)


def _display_path(path: Path) -> str:
    resolved = path.resolve()
    try:
        return str(resolved.relative_to(REPO_ROOT.resolve()))
    except ValueError:
        return str(resolved)
