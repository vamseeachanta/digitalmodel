# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Shared SVG/CSV rendering from the same unrounded, auditable data rows.

All pixel dimensions, colours, tick counts and font sizes below are presentation
choices, not engineering parameters. Ratios display at least three decimals.
CSV, SVG metadata, mark attributes and manifests retain the exported precision.
"""

from __future__ import annotations

from collections import defaultdict
import csv
import json
from pathlib import Path
import shutil
import textwrap
from tempfile import TemporaryDirectory
from typing import Any
import xml.etree.ElementTree as ET

from digitalmodel.common import validate

SVG = "http://www.w3.org/2000/svg"
ET.register_namespace("", SVG)
COLORS = ("#176b9b", "#d05a21", "#328253", "#8155a3", "#a13758", "#756122")


def _display(value: float, ratio: bool) -> str:
    if not ratio:
        return f"{value:.1f}"
    shown = f"{value:.3f}"
    return str(value) if value > 1 and shown == "1.000" else shown


def element(parent: ET.Element, tag: str, **attrs: Any) -> ET.Element:
    """Append a namespaced SVG element."""
    return ET.SubElement(parent, f"{{{SVG}}}{tag}", {k.replace("_", "-"): str(v) for k, v in attrs.items()})


def label(parent: ET.Element, x: float, y: float, text: str, **attrs: Any) -> ET.Element:
    """Append text, escaped by the XML serializer."""
    node = element(parent, "text", x=x, y=y, **attrs)
    node.text = text
    return node


def row(token: str, case: str, series: str, x: float, y: float,
        x_unit: str, y_unit: str, source: str) -> dict[str, Any]:
    """Create one numeric mark and its portable provenance."""
    return dict(token_id=token, case_id=case, series=series, x=x, y=y,
                x_unit=x_unit, y_unit=y_unit, source_file=source)


def write_json(path: Path, value: Any) -> None:
    """Write deterministic JSON, rejecting non-finite values."""
    path.write_text(json.dumps(value, indent=2, allow_nan=False) + "\n", encoding="utf-8")


def _write_pair(output: Path, rows: list[dict[str, Any]], csv_name: str,
                name: str, content: bytes) -> None:
    """Publish uniform records and rendered bytes under sibling names.

    Coordinates and measured values must be finite reals. Metadata may
    contain text, in_scope and buoyed are flags and utilisation is either
    nonnegative or marked "not in scope". Existing destinations must be
    regular files; a directory or other entry is refused before any move.

    The report is absent while the CSV changes. A failed rollback leaves
    the previous files in the named recovery directory and blocks retries.
    """
    if not isinstance(output, Path) or not isinstance(rows, list) or not all(
            isinstance(row, dict) for row in rows):
        raise TypeError("expected an output path and a list of row dictionaries")
    if not rows or not rows[0] or any(row.keys() != rows[0].keys() for row in rows):
        raise ValueError("expected nonempty rows with matching columns")
    if (not isinstance(content, bytes) or not content
            or any(not isinstance(n, str) or Path(n).name != n for n in (csv_name, name))
            or not csv_name.endswith(".csv") or not name.endswith((".md", ".svg"))):
        raise ValueError("expected local CSV and report names and nonempty report bytes")
    for record in rows:
        for field, value in record.items():
            if field in ("in_scope", "buoyed"):
                if not isinstance(value, bool):
                    raise TypeError(f"{field} must be a flag")
            elif field == "utilisation":
                if not (isinstance(value, str) and value == "not in scope"):
                    validate.non_negative(field, value)
            elif field in ("x", "y", "direction_deg", "span_offset_m", "software",
                           "analytical", "difference") or not isinstance(value, str):
                validate.finite(field, value)
    data, report = output / csv_name, output / name
    # Only regular files are replaced; the backup is later removed recursively.
    for target in (data, report):
        if target.exists() and not target.is_file():
            raise IsADirectoryError(f"export destination {target} exists and is not a file")
    backup = output / f".{csv_name}.recovery"
    with TemporaryDirectory(dir=output) as directory:
        staged = Path(directory)
        with (staged / csv_name).open("w", encoding="utf-8", newline="") as stream:
            writer = csv.DictWriter(stream, fieldnames=list(rows[0]))
            writer.writeheader()
            writer.writerows(rows)
        (staged / name).write_bytes(content)
        # Exclusive creation serialises publishers and protects earlier backups.
        backup.mkdir()
        keep_backup = False
        try:
            if data.exists():
                shutil.copy2(data, backup / csv_name)
            if report.exists():
                report.replace(backup / name)
            published_csv = False
            try:
                (staged / csv_name).replace(data)
                published_csv = True
                (staged / name).replace(report)
            except BaseException:
                # Only put the old report back after the old CSV is in place.
                keep_backup = True
                try:
                    if published_csv:
                        if (backup / csv_name).exists():
                            (backup / csv_name).replace(data)
                        else:
                            data.unlink()
                    if (backup / name).exists():
                        (backup / name).replace(report)
                except OSError as exc:
                    raise OSError(f"Export rollback failed. Please recover files from {backup}") from exc
                keep_backup = False
                raise
        finally:
            if not keep_backup:
                shutil.rmtree(backup)


def render_artifact(output: Path, token: str, rows: list[dict[str, Any]], *,
                    title: str, x_title: str, y_title: str,
                    categorical: bool = False, equal_scale: bool = False,
                    annotations: list[dict[str, Any]] | None = None,
                    note: str = "Exported results; method and allowable recorded in manifest.") -> dict[str, Any]:
    """Write a figure and its exact numeric table, returning its manifest entry.

    Each mark requires finite real x and y. Annotations use the same units.
    Equal scale uses positive depth downwards. Category plots use explicit
    case indices in the table and draw unconnected result marks and ranges.
    """
    if not rows:
        raise ValueError("cannot render an empty figure")
    if any("x" not in r or "y" not in r for r in rows):
        raise ValueError("missing plot column x or y")
    rows = [dict(r, x=validate.finite("x", r["x"]), y=validate.finite("y", r["y"]))
            for r in rows]
    annotations = [dict(a, x=validate.finite("x", a.get("x")), y=validate.finite("y", a.get("y")))
                   for a in annotations or []]
    output.mkdir(parents=True, exist_ok=True)
    csv_name, svg_name = token + ".csv", token + ".svg"
    root = ET.Element(f"{{{SVG}}}svg", {
        "viewBox": "0 0 1240 820", "width": "1240", "height": "820",
        "role": "img", "aria-labelledby": "title description"})
    element(root, "title", id="title").text = title
    element(root, "desc", id="description").text = note
    element(root, "metadata").text = json.dumps(rows, allow_nan=False)
    element(root, "rect", width=1240, height=820, fill="white")
    panels = list(dict.fromkeys(r.get("panel", "main") for r in rows))
    root.set("viewBox", f"0 0 1240 {820*len(panels)}")
    root.set("height", str(820*len(panels)))
    root.find(f"{{{SVG}}}rect").set("height", str(820*len(panels)))
    for panel_index, panel in enumerate(panels):
        indexed = [(i, r) for i, r in enumerate(rows) if r.get("panel", "main") == panel]
        _draw_panel(root, indexed, panel=panel, panel_index=panel_index,
                    title=title if panel == "main" else title + " — " + panel,
                    x_title=x_title, y_title=(indexed[0][1].get("panel_y_title") or y_title),
                    categorical=categorical, equal_scale=equal_scale,
                    annotations=annotations, note=note)
    svg = ET.tostring(root, encoding="utf-8", xml_declaration=True) + b"\n"
    _write_pair(output, rows, csv_name, svg_name, svg)
    return {"id": token, "file": svg_name, "csv_file": csv_name, "rows": rows}


def _draw_panel(root: ET.Element, indexed_rows: list[tuple[int, dict[str, Any]]], *,
                panel: str, panel_index: int, title: str, x_title: str, y_title: str,
                categorical: bool, equal_scale: bool,
                annotations: list[dict[str, Any]] | None, note: str) -> None:
    rows = [r for _, r in indexed_rows]
    canvas = element(root, "g", data_panel=panel, transform=f"translate(0 {panel_index*820})", font_family="sans-serif", font_size=13, fill="#26323b")
    label(canvas, 90, 35, title, font_size=20, font_weight="bold")
    left, top, width, height = 95.0, 80.0, 755.0, 580.0
    xs, ys = [r["x"] for r in rows], [r["y"] for r in rows if r.get("axis", "left") == "left"]
    xmin, xmax = min(0, min(xs)), max(xs)
    ymin, ymax = min(0, min(ys)), max(ys)
    if categorical:
        xmin, xmax = min(xs) - 0.5, max(xs) + 0.5
    if xmin == xmax:
        xmax = xmin + 1
    if ymin == ymax:
        ymax = ymin + 1
    if not equal_scale:
        ymax += (ymax - ymin) * 0.08
    sx, sy = width / (xmax - xmin), height / (ymax - ymin)
    if equal_scale:
        sx = sy = min(sx, sy)
    ox = left - xmin * sx
    oy = top - ymin * sy if equal_scale else top + height + ymin * sy
    sy = sy if equal_scale else -sy
    scales = {"left": (oy, sy)}
    axes = element(canvas, "g", id="axes" if panel_index == 0 else f"axes-{panel_index}", data_axis="left", data_x_origin=ox, data_y_origin=oy,
                   data_x_scale=sx, data_y_scale=sy)
    element(axes, "rect", x=left, y=top, width=width, height=height,
            fill="none", stroke="#ccd4da")
    for i in range(6):
        value = ymin + (ymax-ymin)*i/5
        y = oy + value*sy
        element(axes, "line", x1=left, x2=left+width, y1=y, y2=y, stroke="#e6ebef")
        label(axes, left-12, y+4, f"{value:.1f}", text_anchor="end")
        if not categorical:
            value = xmin + (xmax-xmin)*i/5
            x = ox + value*sx
            label(axes, x, top+height+24, f"{value:.1f}", text_anchor="middle")
    right = [r for r in rows if r.get("axis") == "right"]
    if right:
        low, high = min(0, min(r["y"] for r in right)), max(r["y"] for r in right)
        if low == high:
            high = low + 1
        high += (high-low)*0.08
        right_scale = -height/(high-low)
        right_origin = top+height-low*right_scale
        scales["right"] = (right_origin, right_scale)
        right_axes = element(canvas, "g", data_axis="right", data_x_origin=ox,
                             data_y_origin=right_origin, data_x_scale=sx, data_y_scale=right_scale)
        for i in range(6):
            value = low+(high-low)*i/5
            label(right_axes, left+width+8, right_origin+value*right_scale+4, f"{value:.1f}")
        label(canvas, left+width, top-12, "Ratio (-), right axis", text_anchor="end")
    label(canvas, left+width/2, 775, x_title, text_anchor="middle", font_size=15)
    label(canvas, 24, top+height/2, y_title, text_anchor="middle", font_size=15,
          transform=f"rotate(-90 24 {top+height/2})")
    cases = sorted({r["case_id"] for r in rows if r["case_id"]})
    pairs = sorted({case.rsplit("-", 1)[0] for case in cases})
    groups: dict[tuple[str, str, str, int], list[tuple[int, dict[str, Any]]]] = defaultdict(list)
    for index, datum in indexed_rows:
        groups[(datum["case_id"], datum["series"], datum.get("axis", "left"), datum.get("segment", 0))].append((index, datum))
    def style(case: str) -> tuple[str, str]:
        if not case:
            return "#555555", "5 4"
        color = COLORS[pairs.index(case.rsplit("-", 1)[0]) % len(COLORS)]
        return color, "8 4" if case.endswith("SLWR") else "none"
    for (case, series, axis, _segment), points in groups.items():
        oy, sy = scales[axis]
        color, dash = style(case)
        if not categorical or series in {"limit", "zero", "screen"}:
            element(canvas, "polyline", points=" ".join(
                f'{ox+r["x"]*sx:.9f},{oy+r["y"]*sy:.9f}' for _, r in points),
                fill="none", stroke=color, stroke_width=2, stroke_dasharray=dash,
                data_case=case, data_series=series, data_axis=axis)
    oy, sy = scales["left"]
    if equal_scale:
        for case in cases:
            buoyed = [r for r in rows if r["case_id"] == case and r.get("buoyed")]
            if buoyed:
                element(canvas, "polyline", points=" ".join(
                    f'{ox+r["x"]*sx:.9f},{oy+r["y"]*sy:.9f}' for r in buoyed),
                    fill="none", stroke=style(case)[0], stroke_width=6,
                    stroke_dasharray=style(case)[1], data_series="buoyancy",
                    data_case=case)
    if categorical:
        for case in cases:
            values = [r for r in rows if r["case_id"] == case and r["series"].startswith("dynamic_")]
            if len(values) == 2:
                element(canvas, "line", x1=ox+values[0]["x"]*sx, x2=ox+values[0]["x"]*sx,
                        y1=oy+values[0]["y"]*sy, y2=oy+values[1]["y"]*sy,
                        stroke=style(case)[0], stroke_width=2, stroke_dasharray=style(case)[1])
    for index, datum in indexed_rows:
        oy, sy = scales[datum.get("axis", "left")]
        color, dash = style(datum["case_id"])
        mark = element(canvas, "circle", cx=f'{ox+datum["x"]*sx:.9f}', cy=f'{oy+datum["y"]*sy:.9f}',
                r=(6 if datum["series"] == "static" else 3) if categorical else 2,
                fill="white" if datum["series"] in {"static", "dynamic_min"} else color,
                stroke=color, stroke_width=1.5, stroke_dasharray=dash,
                data_row=index, data_x=datum["x"], data_y=datum["y"],
                data_case=datum["case_id"], data_series=datum["series"], data_axis=datum.get("axis", "left"))
        shown = _display(datum["y"], datum["y_unit"] == "-")
        element(mark, "title").text = (f'{datum["case_id"]} {datum["series"]}: '
                                        f'{shown} {datum["y_unit"]}; x={datum["x"]:.1f} {datum["x_unit"]}')
    oy, sy = scales["left"]
    for index, case in enumerate(cases):
        color, dash = style(case)
        y = 95 + index*23
        element(canvas, "line", x1=885, x2=925, y1=y, y2=y, stroke=color, stroke_width=2, stroke_dasharray=dash)
        label(canvas, 935, y+4, case, font_size=12)
        if categorical:
            datum = next(r for r in rows if r["case_id"] == case)
            x = ox+datum["x"]*sx
            label(canvas, x, top+height+20, case, font_size=11,
                  transform=f"rotate(40 {x} {top+height+20})")
    for index, series_name in enumerate(dict.fromkeys(r["series"] for r in rows)):
        label(canvas, 885, 250+index*19, series_name, font_size=10)
    for index, annotation in enumerate(annotations or []):
        x, y = ox+annotation["x"]*sx, oy+annotation["y"]*sy
        ly = 425 + index*34
        element(canvas, "polyline", points=f"{x},{y} 870,{ly} 885,{ly}",
                fill="none", stroke="#6a7680", stroke_width=0.8)
        element(canvas, "rect", x=883, y=ly-16, width=345, height=24, fill="white")
        label(canvas, 890, ly, annotation["label"], font_size=12)
    for index, line in enumerate(textwrap.wrap(note, width=165)):
        label(canvas, 95, 790+index*15, line, font_size=11)


def render_table(output: Path, token: str, rows: list[dict[str, Any]], *,
                 title: str) -> dict[str, Any]:
    """Export uniform records with finite numeric fields and text metadata.

    Utilisation is a nonnegative real or the explicit "not in scope" marker.
    The in_scope flag and provenance fields carry their original values.
    """
    if not rows:
        raise ValueError("cannot render an empty table")
    # Normalize NumPy scalars for the Markdown formatter and JSON manifest.
    rows = [{key: value if isinstance(value, (str, int, float)) else validate.finite(key, value)
             for key, value in record.items()} for record in rows]
    output.mkdir(parents=True, exist_ok=True)
    csv_name, name = token + ".csv", token + ".md"

    def display(field: str, value: Any) -> str:
        return (_display(value, field == "utilisation") if isinstance(value, (int, float)) and not isinstance(value, bool)
                else str(value).replace("|", "\\|"))
    fields = list(rows[0])
    # Digests and portable source labels remain in CSV/manifest provenance.
    fields = [f for f in fields if f not in {"input_sha256", "result_sha256", "source_file"}]
    lines = [title, "", "| " + " | ".join(fields) + " |",
             "| " + " | ".join("---" for _ in fields) + " |"]
    lines += ["| " + " | ".join(display(f, r[f]) for f in fields) + " |" for r in rows]
    _write_pair(output, rows, csv_name, name, ("\n".join(lines) + "\n").encode("utf-8"))
    return {"id": token, "file": name, "csv_file": csv_name, "rows": rows}
