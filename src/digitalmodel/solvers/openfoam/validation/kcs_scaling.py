"""Fixed bare KCS coarse screen, separate from the free Case 2.1 gate."""

from __future__ import annotations

import math
from pathlib import Path

from digitalmodel.common.validate import non_negative, non_negative_values, positive
from digitalmodel.naval_architecture import kcs_geometry as geometry
from digitalmodel.solvers.openfoam.validation import ship_resistance as ship

STEPS = 2000
WINDOW = 400
COARSE = 0.38
ROOT = ship.referent_fixture_path().parents[4]


def configuration(
    scale: float, mesh_scale: float = COARSE
) -> ship.ShipResistanceConfig:
    """Hold Fr, fluid and the wetted-area convention fixed as Lpp changes."""
    if scale not in (1, 2) or not math.isfinite(mesh_scale) or mesh_scale <= 0:
        raise ValueError("Expected scale 1 or 2 and positive mesh_scale")
    ref = ship.load_referent()
    base = ship.ShipResistanceConfig()
    return ship.ShipResistanceConfig(
        name=f"kcs_{scale:g}x",
        lpp=ref.lpp * scale,
        loa=base.loa * scale,
        beam=base.beam * scale,
        draft=base.draft * scale,
        wetted_surface=ref.wetted_surface * scale**2,
        velocity=ref.velocity * math.sqrt(scale),
        reynolds=ref.reynolds * scale**1.5,
        mesh_scale=mesh_scale,
        ranks=1,
        end_time=STEPS,
        write_interval=STEPS,
        averaging_window=WINDOW,
    )


ALLRUN = """#!/bin/sh
set -e
surfaceCheck constant/triSurface/kcs.stl > log.surfaceCheck 2>&1
grep -q 'Surface is closed' log.surfaceCheck
"""
SNAPPY = """surfaceFeatureExtract > log.surfaceFeatureExtract 2>&1
blockMesh > log.blockMesh 2>&1
for i in 1 2 3 4 5 6
do
    topoSet -dict system/topoSetDict.$i > log.topoSet.$i 2>&1
    refineMesh -dict system/refineMeshDict -overwrite > log.refineMesh.$i 2>&1
done
snappyHexMesh -overwrite > log.snappyHexMesh 2>&1
"""
BLOCK = """blockMesh > log.blockMesh 2>&1
python -m digitalmodel.solvers.openfoam.validation.kcs_block_mesh > log.fit 2>&1
subsetMesh -overwrite -patch hull water > log.subsetMesh 2>&1
"""
SOLVE = """checkMesh > log.checkMesh 2>&1
grep -q 'Mesh OK' log.checkMesh
cp -r 0.orig/. 0/
setFields > log.setFields 2>&1
renumberMesh -overwrite > log.renumberMesh 2>&1
interFoam > log.interFoam 2>&1
"""


def generate(
    parent: Path, config: ship.ShipResistanceConfig, *, structured: bool = False
) -> Path:
    """Build a serial rerun_case template including the scaled public surface."""
    grid = geometry.workshop_grid_dir()
    hull = geometry.build_kcs_surface(
        grid / "kcs_bow2.dat", grid / "kcs_stn2.dat", scale=config.lpp
    )
    if not hull.check.closed:
        raise ValueError("KCS grid is not closed")
    placement = ship.hull_placement(config)
    triangles = geometry.transform_surface(
        hull.triangles, mirror_x=True, translate=placement["translate"]
    )
    (parent / config.name).mkdir(parents=True)
    case = ship.build_ship_resistance_case(config, parent)
    geometry.write_stl(triangles, case / "constant/triSurface/kcs.stl")
    # Preserve turbulence intensity and the ratio of turbulence length to Lpp.
    scale = config.lpp / geometry.KCS_MODEL_LPP
    for field, old, new in (
        ("k", "0.00015", 0.00015 * scale),
        ("omega", "2", 2 / math.sqrt(scale)),
        ("nut", "5e-07", 5e-7 * scale**1.5),
    ):
        path = case / "0.orig" / field
        path.write_text(
            path.read_text().replace(f"uniform {old};", f"uniform {new:.12g};")
        )
    gravity = case / "constant/g"
    gravity.write_text(gravity.read_text().replace("-9.81", f"-{ship.GRAVITY}"))
    functions = ROOT / "docs/domains/cfd/benchmarks/dtchull/functions.txt"
    points = " ".join(
        f"({x * config.hull_scale} {-0.8 * config.hull_scale} {placement['waterline_z']})"
        for x in (7, 3, 0, -2, -5)
    )
    probes = next(
        line
        for line in functions.read_text().splitlines()
        if line.startswith("snapshots|")
    )
    (case / "functions.txt").write_text(
        "waveProbes|{ type interfaceHeight; libs (fieldFunctionObjects); "
        f"alpha alpha.water; locations ({points}); }}\n{probes}\n"
    )
    if structured:
        from .kcs_block_mesh import configure

        configure(case, config)
    (case / "Allrun").write_text(ALLRUN + (BLOCK if structured else SNAPPY) + SOLVE)
    (case / "Allrun").chmod(0o755)
    return case


def force_screen(path: Path, config: ship.ShipResistanceConfig) -> dict:
    """Diagnostic tail means only. A small error cannot establish settling."""
    rows = ship.read_force_rows(path, window=0)
    if [r.iteration for r in rows] != list(range(1, STEPS + 1)):
        raise ValueError("Incomplete force history")
    if any(
        not math.isfinite(r.total)
        or not math.isclose(r.total, r.pressure + r.viscous, rel_tol=5e-6, abs_tol=1e-5)
        for r in rows
    ):
        raise ValueError("Inconsistent force components")
    tail = ship.parse_hull_force(path, window=WINDOW)
    previous = -2 * sum(r.total for r in rows[-2 * WINDOW : -WINDOW]) / WINDOW
    if previous <= 0 or sum(r.total for r in rows[-WINDOW:]) >= 0:
        raise ValueError("Expected drag in negative x")

    def coefficient(force_n):
        return ship.resistance_coefficient(
            force_n, config.density, config.wetted_surface, config.velocity
        )

    ct, cp, cv = map(coefficient, (tail.total, tail.pressure, tail.viscous))
    cf = ship.ittc57_friction_coefficient(config.reynolds)
    ref = ship.load_referent()
    matched = config.lpp == ref.lpp
    if matched and (config.reynolds, config.wetted_surface, config.velocity) != (
        ref.reynolds,
        ref.wetted_surface,
        ref.velocity,
    ):
        raise ValueError("Condition mismatch with the fixed bare KCS tank row")
    v1 = ship.v1_total_resistance(ct, ref) if matched else None
    v2a = ship.v2a_pressure_coefficient(cp, ref) if matched else None
    return dict(
        force_N=tail.total,
        ct=ct,
        cp=cp,
        cv=cv,
        cf_ittc57=cf,
        cr=ct - cf,
        cv_error_pct=100 * (cv - cf) / cf,
        cv_ok=abs(cv - cf) / cf <= ship.SHIP_RESISTANCE_CV_TOLERANCE,
        tank_error_pct=100 * v1["relative_error"] if matched else None,
        tank_ok=v1["passed"] if matched else None,
        pressure_ok=v2a["passed"] if matched else None,
        drift_pct=100 * abs(tail.total - previous) / previous,
        scatter_pct=100 * tail.scatter / tail.total,
    )


def residual_peaks(text: str) -> dict:
    """Return the last 100 iterations' peak initial residuals from solverInfo.

    Expect solverInfo text with one # Time header and one complete row for
    each step 1..STEPS. Time and the initial p_rgh, k and omega columns must
    occur once each and contain finite, non-negative decimal numbers.
    """
    if not isinstance(text, str):
        raise TypeError("solverInfo must be text")
    required = ("Time", "p_rgh_initial", "k_initial", "omega_initial")
    header = None
    records = []
    for line in text.splitlines():
        row = line.split()
        if not row:
            continue
        if row[:2] == ["#", "Time"]:
            if header is not None or records:
                raise ValueError("Expected one solverInfo header before the data")
            header = row[1:]
        elif not row[0].startswith("#"):
            records.append(row)
    if not header or any(header.count(name) != 1 for name in required):
        raise ValueError("Invalid solverInfo header for initial residuals")

    # A blank initial residual would shift the final residual into its place.
    for step, row in enumerate(records, 1):
        if len(row) != len(header):
            raise ValueError(
                f"Residual field count at step {step}: "
                f"expected {len(header)}, got {len(row)}"
            )
    if len(records) != STEPS:
        raise ValueError("Incomplete residual history")

    peaks = {}
    for column in required:
        index = header.index(column)
        tokens = [row[index] for row in records]
        # Python float() also accepts digit separators and non-ASCII digits.
        if any("_" in token or not token.isascii() for token in tokens):
            raise ValueError(f"Invalid {column} in residual history")
        try:
            values = non_negative_values(column, [float(token) for token in tokens])
        except ValueError as exc:
            raise ValueError(f"Invalid {column} in residual history") from exc
        if column == "Time":
            if values.tolist() != list(range(1, STEPS + 1)):
                raise ValueError("Incomplete residual history")
        else:
            peaks[column.removesuffix("_initial")] = float(values[-100:].max())
    return peaks


def failures(row: dict) -> list[str]:
    """List failed criteria for a complete L or 2L result dictionary.

    Length must equal the model length or twice it in metres. Drift, scatter
    and peak residuals are finite non-negative real scalars. Settling is
    "settled" or "not settled". Check results are Python booleans. Only at
    2L may the inapplicable tank and pressure checks be absent or null.
    """
    if not isinstance(row, dict):
        raise TypeError("row must be a result dictionary")
    length = positive("lpp_m", row.get("lpp_m"))
    if length not in (geometry.KCS_MODEL_LPP, 2 * geometry.KCS_MODEL_LPP):
        raise ValueError("lpp_m must equal the KCS model length or twice that length")
    matched = length == geometry.KCS_MODEL_LPP
    for key in ("mesh_ok", "cv_ok", "tank_ok", "pressure_ok"):
        value = row.get(key)
        if not matched and key in ("tank_ok", "pressure_ok") and value is None:
            continue
        if not isinstance(value, bool):
            raise ValueError(f"{key} must be a boolean")

    settling = row.get("settling")
    if not isinstance(settling, str) or settling not in ("settled", "not settled"):
        raise ValueError("settling must be 'settled' or 'not settled'")
    checks = {
        "checkMesh": row["mesh_ok"],
        "cycle settling": settling == "settled",
        "drift": non_negative("drift_pct", row.get("drift_pct")) <= 0.2,
        "scatter": non_negative("scatter_pct", row.get("scatter_pct")) <= 1,
    }
    for field in ("p_rgh", "k", "omega"):
        key = field + "_peak"
        checks[field] = non_negative(key, row.get(key)) <= 1e-4
    checks["ITTC"] = row["cv_ok"]
    if matched:
        checks.update(tank=row["tank_ok"], pressure=row["pressure_ok"])
    return [name for name, passed in checks.items() if not passed]


def snapshot_geometry(vtp: bytes, waterline: float) -> dict:
    """Integrate the actual half-hull VTK patch. Both caps have zero vertical flux."""
    import base64
    import xml.etree.ElementTree as ET

    import numpy as np

    xml = ET.fromstring(vtp)
    if xml.get("header_type") != "UInt64" or xml.get("byte_order") != "LittleEndian":
        raise ValueError("Unexpected VTP encoding")

    def array(name, dtype):
        node = xml.find(f".//DataArray[@Name='{name}']")
        data = base64.b64decode(node.text)
        if int.from_bytes(data[:8], "little") != len(data) - 8:
            raise ValueError("Incomplete VTP array")
        return np.frombuffer(data, dtype=dtype, offset=8)

    points = array("Points", "<f4").reshape(-1, 3).astype(float)
    ids = array("connectivity", "<i4")
    ends = array("offsets", "<i4")
    if ends[-1] != len(ids) or np.any(np.diff(np.r_[0, ends]) < 3):
        raise ValueError("Invalid hull polygons")
    triangles = []
    for face in np.split(ids, ends[:-1]):
        for j in range(1, len(face) - 1):
            triangles.append(points[face[[0, j, j + 1]]].tolist())
    return dict(
        hull_faces=len(ends),
        patch_area_m2=2 * geometry.wetted_surface_area(triangles, waterline),
        displacement_m3=2 * geometry.enclosed_volume(triangles, waterline),
    )
