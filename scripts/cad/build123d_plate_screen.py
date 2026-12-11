"""Deterministic build123d capability screen for issue #1786.

One synthetic plate with one through-hole is authored in build123d, written
to STEP, read back with OCP (the OpenCASCADE binding declared in the ``cad``
extra) and compared against closed-form volume and centroid values.

The screen reports one capability result for one part. It does not rank
CAD libraries, score the wider #1786 protocol, or establish mesh quality.
A missing package produces a ``not_run`` manifest, never a pass.

Usage::

    python scripts/cad/build123d_plate_screen.py --output-dir <dir>
"""

import argparse
import importlib.metadata
import importlib.util
import json
import math
import platform
import sys
import time
from dataclasses import asdict, dataclass
from pathlib import Path

SCREEN_ID = "issue-1786-build123d-plate-v1"
REQUIRED_MODULES = {"build123d": "build123d", "OCP": "cadquery-ocp"}

# Screen thresholds, not code limits. Plane and cylinder faces are exact
# analytic surfaces in B-rep and STEP, so OpenCASCADE volume integration
# should reproduce the closed form to far better than these values.
VOLUME_REL_TOL = 1.0e-6
CENTROID_ABS_TOL_MM = 1.0e-4


@dataclass(frozen=True)
class Plate:
    """Synthetic plate in mm: corner at the origin, hole axis along z."""

    length_mm: float = 100.000
    width_mm: float = 60.000
    thickness_mm: float = 10.000
    hole_diameter_mm: float = 20.000
    hole_x_mm: float = 30.000
    hole_y_mm: float = 30.000

    def __post_init__(self):
        values = asdict(self)
        if any(not math.isfinite(v) for v in values.values()):
            raise ValueError("plate dimensions must be finite")
        if (
            min(self.length_mm, self.width_mm, self.thickness_mm, self.hole_diameter_mm)
            <= 0
        ):
            raise ValueError("plate dimensions and hole diameter must be positive")
        r = self.hole_diameter_mm / 2
        if not (
            r < self.hole_x_mm < self.length_mm - r
            and r < self.hole_y_mm < self.width_mm - r
        ):
            raise ValueError("hole must lie strictly inside the plate outline")


def expected_properties(plate: Plate) -> dict:
    """Closed-form volume (mm3) and centroid (mm): block minus cylinder."""
    block = plate.length_mm * plate.width_mm * plate.thickness_mm
    hole = math.pi * (plate.hole_diameter_mm / 2) ** 2 * plate.thickness_mm
    volume = block - hole
    cx = (block * plate.length_mm / 2 - hole * plate.hole_x_mm) / volume
    cy = (block * plate.width_mm / 2 - hole * plate.hole_y_mm) / volume
    return {
        "volume_mm3": volume,
        "centroid_mm": [cx, cy, plate.thickness_mm / 2],
        "solid_count": 1,
    }


def compare(
    expected: dict,
    measured: dict,
    *,
    volume_rel_tol=VOLUME_REL_TOL,
    centroid_abs_tol_mm=CENTROID_ABS_TOL_MM,
) -> dict:
    """Return per-check status; every check must pass for a screen pass."""
    volume_error = (
        abs(measured["volume_mm3"] - expected["volume_mm3"]) / expected["volume_mm3"]
    )
    centroid_error = max(
        abs(m - e) for m, e in zip(measured["centroid_mm"], expected["centroid_mm"])
    )
    checks = {
        "brep_valid": "pass" if measured["brep_valid"] else "fail",
        "solid_count": "pass"
        if measured["solid_count"] == expected["solid_count"]
        else "fail",
        "volume": "pass" if volume_error <= volume_rel_tol else "fail",
        "centroid": "pass" if centroid_error <= centroid_abs_tol_mm else "fail",
    }
    return {
        "checks": checks,
        "volume_rel_error": volume_error,
        "volume_rel_tol": volume_rel_tol,
        "centroid_max_abs_error_mm": centroid_error,
        "centroid_abs_tol_mm": centroid_abs_tol_mm,
        "status": "pass" if set(checks.values()) == {"pass"} else "fail",
    }


def missing_dependencies() -> list:
    """Distribution names whose import module is not importable."""
    return [
        dist
        for module, dist in REQUIRED_MODULES.items()
        if importlib.util.find_spec(module) is None
    ]


def record_environment() -> dict:
    """Interpreter, OS and package versions; no host names or paths."""
    versions = {}
    for dist in REQUIRED_MODULES.values():
        try:
            versions[dist] = importlib.metadata.version(dist)
        except importlib.metadata.PackageNotFoundError:
            versions[dist] = None
    return {
        "python": platform.python_version(),
        "implementation": platform.python_implementation(),
        "os": platform.system(),
        "os_release": platform.release(),
        "machine": platform.machine(),
        "packages": versions,
    }


def build_plate_step(plate: Plate, path: Path) -> Path:
    """Author the plate in build123d (algebra mode) and write STEP in mm."""
    from build123d import Align, Box, Cylinder, Pos, Unit, export_step

    corner = (Align.MIN, Align.MIN, Align.MIN)
    block = Box(plate.length_mm, plate.width_mm, plate.thickness_mm, align=corner)
    # The cutter is twice the plate thickness so no cap face is coincident
    # with a plate face during the boolean.
    cutter = Pos(plate.hole_x_mm, plate.hole_y_mm, plate.thickness_mm / 2) * Cylinder(
        plate.hole_diameter_mm / 2, 2 * plate.thickness_mm
    )
    part = block - cutter
    if not export_step(part, str(path), unit=Unit.MM):
        raise RuntimeError("build123d STEP export reported failure")
    return path


def read_step_properties(path: Path) -> dict:
    """Read STEP with OCP in mm; return validity, solid count, volume, centroid."""
    from OCP.BRepCheck import BRepCheck_Analyzer
    from OCP.BRepGProp import BRepGProp
    from OCP.GProp import GProp_GProps
    from OCP.IFSelect import IFSelect_RetDone
    from OCP.Interface import Interface_Static
    from OCP.STEPControl import STEPControl_Controller, STEPControl_Reader
    from OCP.TopAbs import TopAbs_SOLID
    from OCP.TopExp import TopExp_Explorer

    STEPControl_Controller.Init_s()
    previous = Interface_Static.CVal_s("xstep.cascade.unit")
    try:
        Interface_Static.SetCVal_s("xstep.cascade.unit", "MM")
        reader = STEPControl_Reader()
        if reader.ReadFile(str(path)) != IFSelect_RetDone:
            raise RuntimeError("OCP could not read the STEP file")
        if reader.TransferRoots() < 1:
            raise RuntimeError("OCP transferred no STEP roots")
        shape = reader.OneShape()
    finally:
        Interface_Static.SetCVal_s("xstep.cascade.unit", previous)
    solids = 0
    explorer = TopExp_Explorer(shape, TopAbs_SOLID)
    while explorer.More():
        solids += 1
        explorer.Next()
    props = GProp_GProps()
    BRepGProp.VolumeProperties_s(shape, props)
    centre = props.CentreOfMass()
    return {
        "brep_valid": bool(BRepCheck_Analyzer(shape).IsValid()),
        "solid_count": solids,
        "volume_mm3": props.Mass(),
        "centroid_mm": [centre.X(), centre.Y(), centre.Z()],
    }


def run_screen(output_dir: Path, plate: Plate = Plate()) -> dict:
    """Run the screen and write ``manifest.json`` (plus the STEP if built)."""
    output_dir = Path(output_dir)
    output_dir.mkdir(parents=True, exist_ok=True)
    manifest = {
        "screen": SCREEN_ID,
        "environment": record_environment(),
        "plate_mm": asdict(plate),
        "expected": expected_properties(plate),
        "comparative_ranking": None,
    }
    missing = missing_dependencies()
    if missing:
        manifest.update(
            status="not_run",
            missing=missing,
            reason="capability not established; required packages absent",
        )
    else:
        step = output_dir / "plate.step"
        start = time.perf_counter()
        build_plate_step(plate, step)
        manifest["step_seconds"] = time.perf_counter() - start
        start = time.perf_counter()
        measured = read_step_properties(step)
        manifest["readback_seconds"] = time.perf_counter() - start
        manifest["step_file"] = step.name
        manifest["measured"] = measured
        manifest.update(compare(manifest["expected"], measured))
    (output_dir / "manifest.json").write_text(
        json.dumps(manifest, indent=2) + "\n", encoding="utf-8"
    )
    return manifest


def main(argv=None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--output-dir", type=Path, required=True)
    args = parser.parse_args(argv)
    manifest = run_screen(args.output_dir)
    print(
        json.dumps(
            {"status": manifest["status"], "missing": manifest.get("missing", [])}
        )
    )
    return {"pass": 0, "not_run": 2}.get(manifest["status"], 1)


if __name__ == "__main__":
    sys.exit(main())
