# ABOUTME: Artifact and chart writers for preliminary turning-circle sweeps.
# ABOUTME: Split from turning_circle.py to keep the public estimator module small.
"""Writers for preliminary Nomoto turning-circle tables and charts."""

from __future__ import annotations

import csv
import json
import math
import shutil
import stat
from contextlib import ExitStack
from functools import partial
from pathlib import Path, PurePosixPath, PureWindowsPath
from tempfile import TemporaryDirectory
from typing import Any, Iterable

from digitalmodel.common.validate import finite, finite_values

TIME_HISTORY_HEADERS = [
    "case_id",
    "speed_m_s",
    "speed_kn",
    "rudder_angle_deg",
    "time_s",
    "x_m",
    "y_m",
    "heading_deg",
    "yaw_rate_rad_s",
    "yaw_rate_deg_s",
]

_CROSSING_90 = ("advance_transfer_time_s", "advance_m", "transfer_m")
_CROSSING_180 = ("tactical_diameter_time_s", "tactical_diameter_m")

METRICS_HEADERS = [
    "case_id",
    "speed_m_s",
    "speed_kn",
    "rudder_angle_deg",
    *_CROSSING_90,
    *_CROSSING_180,
    "metric_status",
]

REQUIRED_CHARTS = [
    "trajectory_by_case",
    "yaw_rate_vs_time",
    "heading_vs_time",
    "turning_metrics_vs_rudder_angle",
]

SUPPORTED_TABLE_FORMATS = {"csv", "json"}
SUPPORTED_CHART_FORMATS = {"png", "html"}


def units_metadata() -> dict[str, str]:
    return {
        "speed_m_s": "m/s",
        "speed_kn": "kn",
        "rudder_angle_deg": "deg",
        "time_s": "s",
        "x_m": "m",
        "y_m": "m",
        "heading_deg": "deg",
        "yaw_rate_rad_s": "rad/s",
        "yaw_rate_deg_s": "deg/s",
        "advance_m": "m",
        "transfer_m": "m",
        "tactical_diameter_m": "m",
    }


def provenance_metadata() -> dict[str, Any]:
    return {
        "calculation": "preliminary first-order Nomoto turning-circle estimate",
        "nomoto_equation": "r_dot = (K * delta - r) / T",
        "metric_basis": (
            "advance and transfer use the interpolated 90 deg heading crossing; "
            "tactical diameter uses the interpolated 180 deg heading crossing"
        ),
        "scope_limitations": [
            "Preliminary constant-speed first-order Nomoto estimate only.",
            "Not MMG and not a full MMG maneuvering model.",
            "Not an IMO maneuvering compliance assessment.",
            "No ABS or class compliance conclusion is made.",
        ],
    }


def write_turning_circle_results(
    result: dict[str, Any],
    output_dir: str | Path,
    table_formats: Iterable[str] = ("csv", "json"),
    chart_formats: Iterable[str] = ("png",),
) -> dict[str, Any]:
    """Write a sweep to distinct files in a nonblank output directory.

    Supply provenance and nonempty history and metrics tables with nonblank
    text case IDs, finite real measurements and metric status "ok" or "warning".
    Only a warning row may have an entire missed crossing group set to null.
    JSON also requires metadata and nonempty cases with finite real measurements.
    Case depth and draft may be absent or null when unknown. Pass iterables of
    table (csv/json) and chart (png/html) names, or empty iterables to skip either.
    Sidecar names must be bare file names, nonblank and unambiguous on Windows.
    Existing destinations must be readable, writable regular files.
    """
    if not isinstance(result, dict):
        raise ValueError("result must be a turning-circle sweep dictionary")
    if not isinstance(output_dir, (str, Path)) or not str(output_dir).strip():
        raise ValueError("output_dir must be a nonblank directory path")
    output_path = Path(output_dir)
    table_formats = _validate_formats(table_formats, SUPPORTED_TABLE_FORMATS, "table")

    if not isinstance(result.get("provenance"), dict):
        raise ValueError("provenance must be a dictionary")
    metadata = result.get("metadata", None if "json" in table_formats else {})
    if not isinstance(metadata, dict):
        raise ValueError("metadata must be a dictionary")
    if "json" in table_formats:
        cases = result.get("cases")
        if not isinstance(cases, list) or not cases or not all(isinstance(c, dict) for c in cases):
            raise ValueError("cases must contain sweep case dictionaries")
        for case in cases:
            for field in ("speed_m_s", "speed_kn", "rudder_angle_deg", "duration_s", "dt_s"):
                finite(f"cases.{field}", case.get(field))
            for field in ("water_depth_m", "draft_m"):
                if case.get(field) is not None:
                    finite(f"cases.{field}", case[field])
            nomoto = case.get("nomoto")
            if not isinstance(nomoto, dict):
                raise ValueError("cases.nomoto must contain the sweep coefficients")
            for field in ("K_per_s", "T_s"):
                finite(f"cases.nomoto.{field}", nomoto.get(field))

    sidecar_names = metadata.get("sidecars", {})
    if not isinstance(sidecar_names, dict):
        raise ValueError("sidecars must be a dictionary")
    sidecars = {}
    for key, default in (
        ("provenance", "turning_circle_provenance.json"),
        ("artifact_manifest", "artifact_manifest.json"),
    ):
        name = sidecar_names.get(key, default)
        if not isinstance(name, str) or PureWindowsPath(name).name in ("", ".."):
            raise ValueError(f"{key} must name a file")
        # Keep every output in output_dir, so no planned file can be the parent
        # of another and no missing subdirectory can stop the run part-way.
        if PureWindowsPath(name).name != name or PurePosixPath(name).name != name:
            raise ValueError(f"{key} must be a file name in output_dir, not a path")
        sidecars[key] = output_path / name
    headers = {"time_history": TIME_HISTORY_HEADERS, "metrics": METRICS_HEADERS}
    tables = {}
    if "csv" in table_formats:
        tables = {f"{key}_csv": output_path / f"turning_circle_{key}.csv" for key in headers}
    if "json" in table_formats:
        tables["json"] = output_path / "turning_circle_results.json"
    charts = _chart_paths(metadata, output_path, chart_formats)
    paths = [*tables.values(), sidecars["provenance"]]
    for files in charts.values():
        paths.extend(files.values())
    paths.append(sidecars["artifact_manifest"])

    # Check components before resolve or stat, even when no files exist yet.
    # PureWindowsPath handles both separators and case on every platform.
    targets = set()
    identities = set()
    destinations = {}
    existing = set()
    for path in paths:
        windows = PureWindowsPath(path)
        if windows.drive.startswith(("\\\\?\\", "\\\\.\\")) or any(
            (part != ".." and part.endswith((" ", ".")))
            or any(ch in '<>:"|?*' or ord(ch) < 32 for ch in part)
            for part in windows.parts[1 if windows.anchor else 0:]
        ):
            raise ValueError(f"ambiguous Windows output path: {path}")
        destinations[path] = path.resolve()
        target = PureWindowsPath(destinations[path])
        if target in targets:
            raise ValueError("turning circle output paths collide")
        targets.add(target)
        try:
            info = path.stat()
        except FileNotFoundError:
            continue
        identity = (info.st_dev, info.st_ino)
        if identity in identities:
            raise ValueError("turning circle output paths collide")
        identities.add(identity)
        if not stat.S_ISREG(info.st_mode):
            raise ValueError(f"turning circle destination must name a file: {path}")
        if not info.st_mode & (stat.S_IWUSR | stat.S_IWGRP | stat.S_IWOTH):
            raise PermissionError(f"read-only turning circle destination: {path}")
        existing.add(path)

    for table, columns in headers.items():
        rows = result.get(table)
        if not isinstance(rows, list) or not rows or not all(isinstance(r, dict) for r in rows):
            raise ValueError(f"{table} must contain sweep rows")
        required = set(columns)
        for row in rows:
            missing = required - row.keys()
            if missing:
                raise ValueError(f"{table} is missing {sorted(missing)}")
            if not isinstance(row["case_id"], str) or not row["case_id"].strip():
                raise ValueError(f"{table}.case_id must be nonblank text")
            if table == "metrics":
                status = row["metric_status"]
                if not isinstance(status, str) or status not in ("ok", "warning"):
                    raise ValueError("metrics.metric_status must be ok or warning")
        for field in columns:
            if field in ("case_id", "metric_status"):
                continue
            values = []
            for row in rows:
                if row[field] is None and row.get("metric_status") == "warning" and any(
                    field in group and all(row[key] is None for key in group)
                    for group in (_CROSSING_90, _CROSSING_180)
                ):
                    continue
                values.append(row[field])
            if finite_values(f"{table}.{field}", values).ndim != 1:
                raise ValueError(f"{table}.{field} must contain scalar measurements")

    # Encode the final payload before opening even the first CSV. NumPy real
    # scalars that JSON cannot encode natively use the shared finite check.
    manifest = {"tables": tables, "charts": charts, "sidecars": sidecars}
    artifacts = _stringify(manifest)
    encode = partial(
        json.dumps, indent=2, allow_nan=False, default=partial(finite, "measurement")
    )
    provenance_json = encode(result["provenance"])
    if "json" in tables:
        results_json = encode({
            "metadata": metadata,
            "provenance": result["provenance"],
            "warnings": result.get("warnings", []),
            "cases": result["cases"],
            "metrics": result["metrics"],
            "time_history": result["time_history"],
            "artifacts": artifacts,
        })

    output_path.mkdir(parents=True, exist_ok=True)
    # Stage on the destination filesystem. Keep final names in the JSON and
    # publish the manifest last, after every table and chart has succeeded.
    with TemporaryDirectory(dir=output_path) as work:
        stage = Path(work) / "new"
        backup = Path(work) / "prior"
        stage.mkdir()
        backup.mkdir()
        for path in existing:
            # Probe actual access, including sharing locks, without truncation.
            saved = backup / path.name
            with path.open("r+b") as current, saved.open("wb") as previous:
                shutil.copyfileobj(current, previous)
            shutil.copystat(path, saved)
        if "csv" in table_formats:
            for table, columns in headers.items():
                _write_csv(stage / tables[f"{table}_csv"].name, columns, result[table])
        if "json" in tables:
            (stage / tables["json"].name).write_text(results_json, encoding="utf-8")
        (stage / sidecars["provenance"].name).write_text(provenance_json, encoding="utf-8")
        _write_charts(result, {
            name: {fmt: stage / path.name for fmt, path in files.items()}
            for name, files in charts.items()
        })
        (stage / sidecars["artifact_manifest"].name).write_text(encode(artifacts), encoding="utf-8")

        # A destination can become unavailable after the probe. Undo only
        # completed replacements, in reverse order, if a later one fails.
        with ExitStack() as rollback:
            for path, target in destinations.items():
                source = stage / path.name
                if path in existing:
                    shutil.copymode(backup / path.name, source)
                source.replace(target)
                if path in existing:
                    rollback.callback((backup / path.name).replace, target)
                else:
                    rollback.callback(target.unlink)
            rollback.pop_all()
    return manifest


def _write_csv(path: Path, headers: list[str], rows: list[dict[str, Any]]) -> None:
    with path.open("w", newline="", encoding="utf-8") as stream:
        writer = csv.DictWriter(stream, fieldnames=headers)
        writer.writeheader()
        for row in rows:
            writer.writerow({header: row[header] for header in headers})


def _chart_paths(
    metadata: dict, output_dir: Path, formats: Iterable[str]
) -> dict[str, dict[str, Path]]:
    """Plan chart files from a sweep's chart names and requested png/html formats."""
    formats = _validate_formats(formats, SUPPORTED_CHART_FORMATS, "chart")
    if not formats:
        return {}
    names = _validate_formats(
        metadata.get("required_charts", ()), set(REQUIRED_CHARTS), "required chart"
    ) or REQUIRED_CHARTS
    return {name: {fmt: output_dir / f"{name}.{fmt}" for fmt in formats} for name in names}


def write_turning_circle_charts(
    result: dict[str, Any],
    output_dir: Path,
    chart_formats: Iterable[str] = ("png",),
) -> dict[str, dict[str, Path]]:
    """Write sweep charts to an existing directory for the requested png/html names."""
    charts = _chart_paths(result.get("metadata", {}), output_dir, chart_formats)
    _write_charts(result, charts)
    return charts


def _write_charts(result: dict, charts: dict[str, dict[str, Path]]) -> None:
    """Render a sweep using the planned chart names, formats and paths."""
    for chart_name, files in charts.items():
        title = chart_name.replace("_", " ").title()
        if "png" in files:
            _write_png_chart(result, chart_name, title, files["png"])
        if "html" in files:
            _write_html_chart(result, chart_name, title, files["html"])


def _write_png_chart(
    result: dict[str, Any], chart_name: str, title: str, path: Path
) -> None:
    import matplotlib

    matplotlib.use("Agg")
    import matplotlib.pyplot as plt

    fig, ax = plt.subplots(figsize=(8, 5))
    if chart_name == "trajectory_by_case":
        _plot_time_history(ax, result["time_history"], "x_m", "y_m", by_case=True)
        ax.set_xlabel("Advance x (m)")
        ax.set_ylabel("Transfer y (m)")
    elif chart_name == "yaw_rate_vs_time":
        _plot_time_history(ax, result["time_history"], "time_s", "yaw_rate_deg_s")
        ax.set_xlabel("Time (s)")
        ax.set_ylabel("Yaw rate (deg/s)")
    elif chart_name == "heading_vs_time":
        _plot_time_history(ax, result["time_history"], "time_s", "heading_deg")
        ax.set_xlabel("Time (s)")
        ax.set_ylabel("Heading (deg)")
    elif chart_name == "turning_metrics_vs_rudder_angle":
        _plot_metrics(ax, result["metrics"])
        ax.set_xlabel("Rudder angle (deg)")
        ax.set_ylabel("Distance (m)")
    else:
        raise ValueError(f"unsupported chart name: {chart_name}")
    ax.set_title(title)
    ax.grid(True, alpha=0.3)
    ax.legend(loc="best", fontsize="x-small")
    fig.tight_layout()
    fig.savefig(path)
    plt.close(fig)


def _write_html_chart(
    result: dict[str, Any], chart_name: str, title: str, path: Path
) -> None:
    import plotly.graph_objects as go

    fig = go.Figure()
    if chart_name == "trajectory_by_case":
        _add_time_history_traces(fig, result["time_history"], "x_m", "y_m")
        x_title, y_title = "Advance x (m)", "Transfer y (m)"
    elif chart_name == "yaw_rate_vs_time":
        _add_time_history_traces(
            fig, result["time_history"], "time_s", "yaw_rate_deg_s"
        )
        x_title, y_title = "Time (s)", "Yaw rate (deg/s)"
    elif chart_name == "heading_vs_time":
        _add_time_history_traces(fig, result["time_history"], "time_s", "heading_deg")
        x_title, y_title = "Time (s)", "Heading (deg)"
    elif chart_name == "turning_metrics_vs_rudder_angle":
        _add_metric_traces(fig, result["metrics"])
        x_title, y_title = "Rudder angle (deg)", "Distance (m)"
    else:
        raise ValueError(f"unsupported chart name: {chart_name}")
    fig.update_layout(title_text=title)
    fig.update_xaxes(title_text=x_title)
    fig.update_yaxes(title_text=y_title)
    fig.write_html(path, include_plotlyjs=True, full_html=True)


def _plot_time_history(
    ax: Any, rows: list[dict[str, Any]], x_key: str, y_key: str, by_case: bool = False
) -> None:
    group_key = "case_id" if by_case else "rudder_angle_deg"
    for label, grouped in _group_rows(rows, group_key).items():
        ordered = sorted(grouped, key=lambda row: row["time_s"])
        ax.plot(
            [row[x_key] for row in ordered],
            [row[y_key] for row in ordered],
            label=str(label),
        )


def _plot_metrics(ax: Any, rows: list[dict[str, Any]]) -> None:
    for speed, grouped in _group_rows(rows, "speed_kn").items():
        ordered = sorted(grouped, key=lambda row: row["rudder_angle_deg"])
        x_values = [row["rudder_angle_deg"] for row in ordered]
        ax.plot(
            x_values,
            [_chart_value(row["advance_m"]) for row in ordered],
            marker="o",
            label=f"{speed:g} kn advance",
        )
        ax.plot(
            x_values,
            [_chart_value(row["tactical_diameter_m"]) for row in ordered],
            marker="s",
            label=f"{speed:g} kn tactical",
        )


def _add_time_history_traces(
    fig: Any, rows: list[dict[str, Any]], x_key: str, y_key: str
) -> None:
    import plotly.graph_objects as go

    for case_id, grouped in _group_rows(rows, "case_id").items():
        ordered = sorted(grouped, key=lambda row: row["time_s"])
        fig.add_trace(
            go.Scatter(
                x=[row[x_key] for row in ordered],
                y=[row[y_key] for row in ordered],
                mode="lines",
                name=str(case_id),
            )
        )


def _add_metric_traces(fig: Any, rows: list[dict[str, Any]]) -> None:
    import plotly.graph_objects as go

    for speed, grouped in _group_rows(rows, "speed_kn").items():
        ordered = sorted(grouped, key=lambda row: row["rudder_angle_deg"])
        x_values = [row["rudder_angle_deg"] for row in ordered]
        fig.add_trace(
            go.Scatter(
                x=x_values,
                y=[row["advance_m"] for row in ordered],
                mode="lines+markers",
                name=f"{speed:g} kn advance",
            )
        )
        fig.add_trace(
            go.Scatter(
                x=x_values,
                y=[row["tactical_diameter_m"] for row in ordered],
                mode="lines+markers",
                name=f"{speed:g} kn tactical",
            )
        )


def _group_rows(
    rows: list[dict[str, Any]], key: str
) -> dict[Any, list[dict[str, Any]]]:
    grouped: dict[Any, list[dict[str, Any]]] = {}
    for row in rows:
        grouped.setdefault(row[key], []).append(row)
    return grouped


def _chart_value(value: Any) -> float:
    return math.nan if value is None else float(value)


def _validate_formats(
    values: Iterable[str], supported: set[str], label: str
) -> tuple[str, ...]:
    """Materialize an iterable of distinct supported format or chart names."""
    if isinstance(values, (str, bytes)) or not isinstance(values, Iterable):
        raise ValueError(f"supply {label} formats as a sequence of names")
    names = tuple(values)
    for value in names:
        if not isinstance(value, str) or value not in supported:
            raise ValueError(f"unsupported {label} format: {value!r}")
    if len(set(names)) != len(names):
        raise ValueError(f"duplicate {label} names collide")
    return names


def _stringify(value: Any) -> Any:
    if isinstance(value, Path):
        return str(value)
    if isinstance(value, dict):
        return {key: _stringify(item) for key, item in value.items()}
    return value
