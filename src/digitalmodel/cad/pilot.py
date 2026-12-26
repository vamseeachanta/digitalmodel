# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Headless, local DXF, DWG and STEP batch exports with a check record for every input."""

from __future__ import annotations

import argparse
import hashlib
import json
import os
import shlex
import sys
import threading
import time
from dataclasses import asdict, replace
from importlib.metadata import PackageNotFoundError, version
from pathlib import Path
from typing import Any, Sequence

from digitalmodel.common import validate

from .converter import DwgConverter, convert_dwg
from .dxf import read_dxf
from .models import CadGeometry, LengthUnit
from .reader import read_cad
from .units import resolve_units

_CHECKS = ("input", "geometry_and_units", "json", "svg", "artifacts")
_DWG_CHECKS = ("input", "dwg_to_dxf", *_CHECKS[1:])
_STEP_CHECKS = ("input", "step_check", "stl", "gltf", "artifacts")
_STEP_SUFFIXES = (".step", ".stp")
_SVG = "{http://www.w3.org/2000/svg}"
_WINDOWS = os.name == "nt"


def _split_command(text: str) -> list[str]:
    """Split ``--dwg-command`` text into arguments; no shell runs them.

    POSIX: ``shlex`` shell rules, so a backslash escapes the next character.
    Windows: backslashes are kept (``shlex`` non-POSIX mode) and one matching
    pair of surrounding double or single quotes is removed from each argument,
    so ``C:\\tools\\dwg2dxf.exe`` and ``"C:\\Program Files\\x.exe"`` both work.
    Unbalanced quotes raise ``ValueError`` on both.
    """
    if not _WINDOWS:
        return shlex.split(text)
    return [
        part[1:-1] if len(part) >= 2 and part[0] == part[-1] and part[0] in "\"'" else part
        for part in shlex.split(text, posix=False)
    ]


def _write_svg(geometry: CadGeometry, destination: Path) -> None:
    """Render an XY preview of accepted metre geometry, without source styling."""
    import ezdxf
    from ezdxf.addons.drawing import Frontend, RenderContext, layout, svg
    from ezdxf.addons.drawing.config import BackgroundPolicy, ColorPolicy, Configuration

    # Rebuild only accepted primitives: no second source read, block expansion,
    # hidden layers or unsupported entities can change the preview's geometry.
    doc = ezdxf.new()
    doc.units = 6  # Metres, as established by the existing CAD reader.
    model = doc.modelspace()
    for entity in geometry.entities:
        points = [geometry.points[index] for index in entity.indices]
        if entity.kind == "point":
            model.add_point(points[0])
        elif entity.kind == "line":
            model.add_line(*points)
        elif entity.kind == "polyline":
            model.add_polyline3d(points)
        else:
            model.add_3dface(points)
    backend = svg.SVGBackend()
    # Chosen preview styling: mode 3 draws an X so isolated points are visible;
    # positive point size is in drawing units, hence 0.01 m in this metre model.
    # The 0.01 m marker is a presentation choice, not a geometry tolerance.
    # ezdxf POINT styling and virtual_entities() units:
    # https://ezdxf.readthedocs.io/en/stable/dxfentities/point.html
    config = Configuration(
        background_policy=BackgroundPolicy.WHITE,
        color_policy=ColorPolicy.BLACK,
        pdmode=3,
        pdsize=0.01,  # Display symbol only; JSON retains point coordinates.
    )
    Frontend(RenderContext(doc), backend, config=config).draw_layout(model)
    # Page defaults to millimetres; a 200 by 200 mm square is chosen to bound
    # the preview equally in both axes. Page size sets no acceptance criterion
    # and does not change JSON coordinates. Source: ezdxf 1.4.5,
    # addons/drawing/layout.py, Page.units default (Units.mm).
    destination.write_text(backend.get_string(layout.Page(200, 200)), encoding="utf-8")


def _validate_artifacts(directory: Path, payload: str) -> None:
    """Check JSON round-trip and a parsed SVG containing graphical elements."""
    from defusedxml import ElementTree as ET

    saved = json.loads((directory / "geometry.json").read_text(encoding="utf-8"))
    if saved != json.loads(payload):
        raise ValueError("JSON round-trip failed")
    root = ET.parse(directory / "preview.svg").getroot()
    graphics = {
        f"{_SVG}{tag}"
        for tag in ("path", "line", "polyline", "polygon", "circle", "ellipse")
    }
    if root.tag != f"{_SVG}svg" or not any(
        node.tag in graphics for node in root.iter()
    ):
        raise ValueError("SVG contains no graphical elements")


def _step_exports(snapshot: Path, row: dict[str, Any], deflection: float) -> None:
    """Run the kernel check, STL and glTF exports and their artifact check."""
    from .export import write_gltf, write_stl
    from .step_check import check_step
    from .step_mesh import tessellate_step

    result = check_step(snapshot)
    row["step"] = json.loads(json.dumps(asdict(result), allow_nan=False))
    if not result.valid or result.volume_m3 <= 0:
        raise ValueError("STEP solid is not a valid closed volume")
    row["checks"]["step_check"] = "pass"
    geometry = tessellate_step(snapshot, deflection)
    facets = write_stl(geometry, snapshot.with_name("mesh.stl"))["facets"]
    row["checks"]["stl"] = "pass"
    write_gltf(geometry, snapshot.with_name("mesh.gltf"))
    row["checks"]["gltf"] = "pass"
    gltf = json.loads(snapshot.with_name("mesh.gltf").read_text(encoding="utf-8"))
    if (snapshot.with_name("mesh.stl").stat().st_size != 84 + 50 * facets
            or gltf["asset"]["version"] != "2.0"
            or gltf["accessors"][1]["count"] != 3 * facets):
        raise ValueError("STL or glTF artifact does not match the facet count")
    row["checks"]["artifacts"] = "pass"


def _convert(
    source: Path,
    index: int,
    output: Path,
    units: LengthUnit | None,
    deflection: float | None = None,
    converter: DwgConverter | None = None,
) -> dict[str, Any]:
    started = time.perf_counter()
    suffix = source.suffix.casefold()
    is_step = suffix in _STEP_SUFFIXES
    kind = "step" if is_step else "dwg" if suffix == ".dwg" else "dxf"
    checks = {"step": _STEP_CHECKS, "dwg": _DWG_CHECKS, "dxf": _CHECKS}[kind]
    row: dict[str, Any] = {
        "index": index,
        "format": kind,
        "input_sha256": None,
        "status": "fail",
        "checks": dict.fromkeys(checks, "not_run"),
        "outputs": {},
    }
    stage = "input"
    try:
        if not (is_step or suffix in (".dxf", ".dwg")) or not source.is_file():
            raise ValueError("A regular DXF, DWG or STEP input is required")
        content = source.read_bytes()
        row["input_sha256"] = hashlib.sha256(content).hexdigest()
        directory = output / f"{index:04d}"
        directory.mkdir()
        snapshot = directory / f"source.{kind}"
        snapshot.write_bytes(content)
        row["checks"][stage] = "pass"
        if is_step:
            _step_exports(snapshot, row, deflection)
            row["outputs"] = {"stl": f"{index:04d}/mesh.stl", "gltf": f"{index:04d}/mesh.gltf"}
            row["status"] = "pass"
            return row
        if kind == "dwg":
            # The converter reads the digest-identified snapshot and keeps its
            # DXF and log in a fresh cad-converter-* subfolder of this input's
            # directory, not the caller's work_dir. On Python 3.12 mkdtemp
            # returns os.path.abspath of that folder, so the entry is built from
            # the folder and file names, not by comparing path text.
            converted = convert_dwg(snapshot, replace(converter, work_dir=directory))
            row["checks"]["dwg_to_dxf"] = "pass"
            row["outputs"]["dxf"] = (
                f"{index:04d}/{converted.parent.name}/{converted.name}"
            )
            geometry = replace(read_dxf(converted, units), format="dwg")
        else:
            geometry = read_cad(snapshot, units=units)
        stage = "geometry_and_units"
        row["checks"][stage] = "pass"
        stage = "json"
        payload = json.dumps(asdict(geometry), indent=2, allow_nan=False) + "\n"
        (directory / "geometry.json").write_text(payload, encoding="utf-8")
        row["checks"][stage] = "pass"
        stage = "svg"
        _write_svg(geometry, directory / "preview.svg")
        row["checks"][stage] = "pass"
        stage = "artifacts"
        _validate_artifacts(directory, payload)
        row["checks"][stage] = "pass"
        row["outputs"].update(
            json=f"{index:04d}/geometry.json", svg=f"{index:04d}/preview.svg"
        )
        row["status"] = "pass"
    except Exception as error:
        # Each input must leave a result and later inputs must still be checked.
        # Raw library exceptions can expose source content and local paths.
        # The failed stage is the first check that has not passed.
        stage = next(k for k, v in row["checks"].items() if v == "not_run")
        row["checks"][stage] = "fail"
        row["outputs"] = {}
        extra = "cad" if is_step else "drawings"
        row["error"] = (
            f"dependency_unavailable: install digitalmodel[{extra}]"
            if isinstance(error, ImportError)
            else f"{stage}_failed"
        )
    finally:
        row["elapsed_seconds"] = round(time.perf_counter() - started, 1)
    return row


def run_dxf_pilot(
    paths: Sequence[str | Path],
    output: str | Path,
    *,
    units: LengthUnit | None = None,
    step_deflection_m: float | None = None,
    dwg_converter: DwgConverter | None = None,
) -> dict[str, Any]:
    """Export a nonempty DXF, DWG and STEP batch into a new directory with report.json.

    A ``.dxf`` input gets normalized JSON and an XY SVG preview. A ``.step`` or
    ``.stp`` input gets the kernel check (``check_step``), whose validity, solid
    count, bounding box and volume are logged in its row, then a tessellation
    with chord deflection ``step_deflection_m`` written as STL and glTF.
    ``step_deflection_m`` is required when any STEP input is given and, when
    given, is a real, finite value > 0 in metres (``validate.positive``):
    booleans, None, NaN, complex, text, masked, datetime and timedelta values
    raise ``TypeError`` or ``ValueError`` before the destination is created.
    A STEP solid that is not valid or has no positive volume fails its check.

    A ``.dwg`` input is converted by ``dwg_converter`` (a ``DwgConverter``,
    required when any DWG input is given) and the DXF it writes then gets the
    DXF checks; ``dwg_to_dxf`` fails on a nonzero exit, a timeout or no output.
    Its ``timeout_seconds`` must be real, finite, > 0 and <= ``threading.TIMEOUT_MAX``
    (``validate.in_range``; booleans are refused). Each conversion runs in, and
    keeps its DXF and log in, a fresh ``cad-converter-*`` subfolder of that input's
    numbered directory, and ``outputs.dxf`` records that path; the converter's
    ``work_dir`` is unused. ``output`` is made absolute once, before any input is
    read, with ``os.path.abspath``: a relative path is taken from the current
    directory and ``..`` is removed as text (``a/link/..`` is ``a``, as ``cd``
    in a shell gives), the same rule ``tempfile.mkdtemp`` applies on Python 3.12.
    A converted DXF shows the tool ran, not that its geometry is faithful.

    ``paths`` is a sequence (not one ``str``, bytes or path) of ``str`` or
    ``os.PathLike`` entries; ``output`` is one ``str`` or ``os.PathLike`` text path
    (bytes, None, numbers and booleans raise ``TypeError``); ``units`` is None
    or one of m, mm, cm, in, ft. Other values raise before the destination exists.

    Only inputs passing all of their checks (five for DXF and STEP, six for DWG)
    count toward the issue's 90% target.
    Partial files from failures are retained but are absent from ``outputs``.
    The report uses indices and digests rather than source names or locations.
    An existing destination is refused; no input or earlier output is replaced.
    """
    started = time.perf_counter()
    if isinstance(paths, (str, bytes, os.PathLike)):
        raise TypeError("paths must be a sequence of DXF, DWG or STEP paths")
    sources = [Path(path) for path in paths]
    if units is not None:
        resolve_units(None, units)
    if not sources:
        raise ValueError("Supply at least one DXF or STEP input")
    deflection = None
    if step_deflection_m is not None:
        deflection = validate.positive("step_deflection_m", step_deflection_m)
    elif any(path.suffix.casefold() in _STEP_SUFFIXES for path in sources):
        raise ValueError("step_deflection_m is required for STEP inputs")
    if dwg_converter is not None:
        if not isinstance(dwg_converter, DwgConverter):
            raise TypeError("dwg_converter must be a DwgConverter")
        validate.in_range(
            "dwg_converter.timeout_seconds", dwg_converter.timeout_seconds,
            0, threading.TIMEOUT_MAX, low_inclusive=False,
        )
    elif any(path.suffix.casefold() == ".dwg" for path in sources):
        raise ValueError("dwg_converter is required for DWG inputs")
    # Path() first: it refuses bytes, None, numbers and booleans with TypeError,
    # and os.path.abspath would return bytes for bytes.
    destination = Path(os.path.abspath(Path(output)))
    destination.mkdir(parents=True, exist_ok=False)
    rows = [
        _convert(path, index, destination, units, deflection, dwg_converter)
        for index, path in enumerate(sources, 1)
    ]
    succeeded = sum(row["status"] == "pass" for row in rows)
    try:
        ezdxf_version = version("ezdxf")
    except PackageNotFoundError:
        ezdxf_version = "unavailable"
    report = {
        "schema_version": 2,
        "toolchain": {
            "python": sys.version.split()[0],
            "ezdxf": ezdxf_version,
            # Executable name only: a full location can expose the local machine.
            "dwg_converter": Path(dwg_converter.command[0]).name if dwg_converter else None,
        },
        "scope": (
            "DXF strict primitives, and DWG through a caller's DXF converter, to JSON "
            "and XY SVG; STEP solids to STL and glTF"
        ),
        "total": len(rows),
        "succeeded": succeeded,
        "success_percent": round(100 * succeeded / len(rows), 1),
        "required_percent": 90.0,
        "accepted": succeeded * 10 >= len(rows) * 9,
        "elapsed_seconds": round(time.perf_counter() - started, 1),
        "files": rows,
    }
    (destination / "report.json").write_text(
        json.dumps(report, indent=2, allow_nan=False) + "\n", encoding="utf-8"
    )
    return report


def main(argv: Sequence[str] | None = None) -> int:
    """Return 0 at target, 1 below target and 2 for setup errors."""
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("inputs", nargs="+", type=Path)
    parser.add_argument("--output", required=True, type=Path, help="new output directory")
    parser.add_argument("--units", choices=("m", "mm", "cm", "in", "ft"))
    parser.add_argument("--step-deflection", type=float, help="STEP chord deflection, m")
    parser.add_argument("--dwg-command", help="DWG to DXF argument vector with "
                        "{input} and {output}; split by shlex (POSIX rules, or keeping "
                        "backslashes on Windows), never run by a shell")
    parser.add_argument("--dwg-timeout", type=float, help="DWG converter timeout, s "
                        "(> 0, at most threading.TIMEOUT_MAX)")
    args = parser.parse_args(argv)
    try:
        converter = None
        if args.dwg_command is not None:
            if args.dwg_timeout is None:
                raise ValueError("--dwg-timeout is required with --dwg-command")
            converter = DwgConverter(command=tuple(_split_command(args.dwg_command)),
                                     timeout_seconds=args.dwg_timeout,
                                     work_dir=args.output)
        report = run_dxf_pilot(args.inputs, args.output, units=args.units,
                               step_deflection_m=args.step_deflection,
                               dwg_converter=converter)
    except (OSError, TypeError, ValueError):
        print(
            "Cannot create pilot output; supply inputs and a new writable directory.",
            file=sys.stderr,
        )
        return 2
    print(
        f"CAD exports: {report['succeeded']}/{report['total']}; "
        f"{report['success_percent']:.1f}%"
    )
    return 0 if report["accepted"] else 1


if __name__ == "__main__":
    raise SystemExit(main())
