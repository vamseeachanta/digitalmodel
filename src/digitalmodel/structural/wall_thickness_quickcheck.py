"""Engine runner for the wall-thickness quickcheck workflow."""

from __future__ import annotations

import csv
import importlib.util
import json
from pathlib import Path
from typing import Any

from digitalmodel.common import validate


def _repo_root() -> Path:
    return Path(__file__).resolve().parents[3]


def _load_quickcheck_module():
    module_path = (
        _repo_root()
        / "examples"
        / "structural"
        / "wall_thickness_quickcheck"
        / "quick_check.py"
    )
    spec = importlib.util.spec_from_file_location(
        "digitalmodel_wall_thickness_quick_check", module_path
    )
    if spec is None or spec.loader is None:
        raise ImportError(f"Cannot load wall-thickness quickcheck: {module_path}")
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def _resolve_path(config_dir: Path, value: str | Path) -> Path:
    path = Path(value)
    if path.is_absolute():
        return path
    return config_dir / path


def _selection_rows(payload: dict[str, Any]) -> list[dict[str, Any]]:
    rows = []
    for branch, selection in payload["selection"].items():
        rows.append(
            {
                "branch": branch,
                "selected_standard_label": selection["selected_standard_label"],
                "selected_standard_wall_mm": selection["selected_standard_wall_mm"],
                "selected_standard_wall_in": selection["selected_standard_wall_in"],
                "nonstandard_minimum_wall_mm": selection[
                    "nonstandard_minimum_wall_mm"
                ],
                "governing_check": selection["governing_check"],
                "governing_utilisation": selection["governing_utilisation"],
            }
        )
    return rows


def _write_selection_csv(payload: dict[str, Any], output_path: Path) -> None:
    rows = _selection_rows(payload)
    output_path.parent.mkdir(parents=True, exist_ok=True)
    with output_path.open("w", newline="", encoding="utf-8") as stream:
        writer = csv.DictWriter(stream, fieldnames=list(rows[0]))
        writer.writeheader()
        writer.writerows(rows)


# Check names the wall-thickness engine reports for each code. A cached point
# must carry exactly these, so a dropped check cannot pass by omission.
_REQUIRED_CHECKS = {
    "DNV-ST-F101": frozenset(
        {"collapse", "combined_loading", "pressure_containment", "propagation_buckling"}
    ),
    "API-RP-1111": frozenset({"burst", "collapse", "propagation"}),
}


def _validate_cache(payload: dict[str, Any], quick_check: Any) -> None:
    """Replay the cached standard-wall decisions before publishing any files.

    Accepted domain: a cache written by ``quick_check.run_compute`` for the
    example's own case. The case must equal ``quick_check.CASE`` (the sweep was
    computed for it), the external pressure must equal rho * g * depth in Pa and
    MPa, every sweep point must carry exactly the engine checks of every code,
    every number must be a finite real (``digitalmodel.common.validate``; no
    Booleans, None, NaN or text), each published minimum must agree with the
    sweep and be minimal at 0.001 mm precision, and the arrestor sizing must
    replay and give a crossover pressure at least the external pressure.
    """
    try:
        case = payload["case"]
        depth = validate.non_negative("water_depth_m", case["water_depth_m"])
        pressure_pa = validate.non_negative("external_pressure_pa", payload["external_pressure_pa"])
        pressure_mpa = validate.non_negative(
            "external_pressure_mpa", payload["external_pressure_mpa"]
        )
        expected_pa = quick_check.external_pressure_from_depth(depth)
        if (pressure_pa != round(expected_pa, 3)
                or pressure_mpa != round(expected_pa / 1e6, 6)):
            raise ValueError(
                f"external pressure {pressure_pa} Pa / {pressure_mpa} MPa disagrees with "
                f"{quick_check.SEAWATER_DENSITY} * {quick_check.GRAVITY} * {depth} = {expected_pa} Pa"
            )
        if case != quick_check.CASE:
            raise ValueError("cached case differs from the case the sweep was computed for")
        codes = case["codes"]
        if not codes or set(codes) - set(_REQUIRED_CHECKS) or len(set(codes)) != len(codes):
            raise ValueError(f"unsupported design codes {codes!r}")
        if not payload["sweep"]:
            raise ValueError("cached sweep is empty")
        if payload["standard_walls"] != quick_check.asme_b36_10_standard_walls():
            raise ValueError("cached standard wall series differs from the example")
        for point in payload["sweep"]:
            mm = validate.positive("wall_thickness_mm", point["wall_thickness_mm"])
            inches = validate.positive("wall_thickness_in", point["wall_thickness_in"])
            if round(mm / quick_check.INCH_TO_MM, 4) != inches:
                raise ValueError("wall_thickness_in disagrees with wall_thickness_mm")
            if point["standard_labels"] != quick_check.standard_labels_for_wall(mm):
                raise ValueError("standard wall label disagrees with wall_thickness_mm")
            if [code["code_label"] for code in point["codes"]] != codes:
                raise ValueError(f"cached wall {mm} mm does not cover codes {codes!r}")
            for code in point["codes"]:
                if set(code["checks"]) != _REQUIRED_CHECKS[code["code_label"]]:
                    raise ValueError(
                        f"cached wall {mm} mm {code['code_label']} checks "
                        f"{sorted(code['checks'])} differ from "
                        f"{sorted(_REQUIRED_CHECKS[code['code_label']])}"
                    )
            for _, check, value in quick_check.iter_check_values(point, True):
                validate.non_negative(check, value)
        for branch, propagation in (("with_arrestors", False), ("without_arrestors", True)):
            selection = payload["selection"][branch]
            minimum = validate.positive(
                "nonstandard_minimum_wall_mm", selection["nonstandard_minimum_wall_mm"]
            )
            for point in payload["sweep"]:
                wall = point["wall_thickness_mm"]
                if (wall >= minimum) != quick_check.point_passes(point, propagation):
                    raise ValueError(
                        f"{branch} minimum {minimum} mm is contradicted by the "
                        f"cached wall {wall} mm"
                    )
            # The sweep alone cannot locate the threshold between two points.
            if (minimum != round(minimum, 3)
                    or not quick_check.engine_wall_passes(minimum, propagation)
                    or quick_check.engine_wall_passes(round(minimum - 0.001, 3), propagation)):
                raise ValueError(f"{branch} minimum {minimum} mm disagrees with the engine")
            expected = quick_check.select_standard_wall(
                payload, include_propagation=propagation, nonstandard_minimum_mm=minimum,
            )
            validate.non_negative("governing_utilisation", selection["governing_utilisation"])
            if (minimum > expected["selected_standard_wall_mm"]
                    or any(selection[key] != value for key, value in expected.items())):
                raise ValueError(f"{branch} selection disagrees with the cached sweep")
        sizing = payload["buckle_arrestor_sizing"]
        for field in ("pipe_wall_mm", "arrestor_wall_mm", "arrestor_length_m", "crossover_pressure_mpa"):
            validate.positive(field, sizing[field])
        pipe = payload["selection"]["with_arrestors"]["selected_standard_wall_mm"]
        extra = validate.non_negative("additional_wall_mm", sizing["additional_wall_mm"])
        if sizing["pipe_wall_mm"] != pipe or round(pipe + extra, 3) != sizing["arrestor_wall_mm"]:
            raise ValueError("cached arrestor dimensions disagree with the selected pipe")
        if sizing["crossover_pressure_mpa"] < pressure_mpa:
            raise ValueError(
                f"arrestor crossover pressure {sizing['crossover_pressure_mpa']} MPa is "
                f"below the external pressure {pressure_mpa} MPa"
            )
        if sizing != quick_check.buckle_arrestor_sizing(payload):
            raise ValueError("cached arrestor sizing disagrees with the propagation calculation")
    except (KeyError, TypeError, AttributeError, RuntimeError) as exc:
        raise ValueError(f"invalid wall-thickness cache: {exc}") from exc


class WallThicknessQuickCheck:
    """Thin adapter around the wall-thickness quickcheck example scripts."""

    def router(self, cfg: dict[str, Any]) -> dict[str, Any]:
        config_dir = Path(cfg.get("_config_dir_path", Path.cwd()))
        quickcheck_cfg = cfg.get("wall_thickness", {}).get("quickcheck", {})
        cache_path = _resolve_path(config_dir, quickcheck_cfg["cache"])
        html_path = _resolve_path(config_dir, quickcheck_cfg["output_html"])
        json_path = _resolve_path(config_dir, quickcheck_cfg["output_json"])
        csv_path = _resolve_path(config_dir, quickcheck_cfg["output_csv"])

        quick_check = _load_quickcheck_module()
        payload = quick_check.run_from_cache(cache_path)
        _validate_cache(payload, quick_check)
        html_path.parent.mkdir(parents=True, exist_ok=True)
        quick_check.write_report(payload, html_path)
        json_path.parent.mkdir(parents=True, exist_ok=True)
        json_path.write_text(
            json.dumps(payload, indent=2, sort_keys=True) + "\n",
            encoding="utf-8",
        )
        _write_selection_csv(payload, csv_path)

        cfg.setdefault("wall_thickness", {})
        cfg["wall_thickness"]["quickcheck"] = {
            **quickcheck_cfg,
            "report_html": str(html_path),
            "result_json": str(json_path),
            "result_csv": str(csv_path),
            "selection": payload["selection"],
            "buckle_arrestor_sizing": payload["buckle_arrestor_sizing"],
        }
        return cfg
