"""Read back the native files written by paired_inputs, independently of the input row."""

from __future__ import annotations

import hashlib
import math
import re
import struct
from pathlib import Path
from typing import Any

import numpy as np
import yaml

from digitalmodel.common import validate

from .aqwa_backend import _fmt_coord
from .aqwa_deck_basis import active_records, read_aqwa_basis
from .diffraction_units import (
    density_t_m3_to_kg_m3,
    inertia_t_m2_to_kg_m2,
    rad_per_s_to_period_s,
    tonnes_to_kg,
)
from .external_matrix_contract import ORCAWAVE_ORIGINS, ORCAWAVE_PER_CANONICAL
from .mesh_preflight import read_gdf_mesh, validate_symmetry


# OrcaWave Help, Data: Model: the SI system fixes g, but the page states no
# number. 9.80665 m/s2 (standard gravity) is assumed, not read from OrcaWave.
ORCAWAVE_SI_GRAVITY_M_S2 = 9.80665
ASSUMED_VALUES = {
    "orcawave.gravity_m_s2": (
        "9.80665 m/s2 assumed for OrcaWave SI units; "
        "OrcaWave Help, Data: Model, gives no numerical value"
    ),
}


def _signature(panels: list[list[tuple[float, ...]]]) -> dict[str, Any]:
    """Hash ordered panel corners, independent of node numbering and triangle padding."""
    digest = hashlib.sha256()
    for panel in panels:
        digest.update(bytes([len(panel)]))
        for vertex in panel:
            digest.update(struct.pack("<3d", *vertex))
    return {"panels": len(panels), "sha256": digest.hexdigest()}


def _gdf_signature(path: Path) -> dict[str, Any]:
    mesh = read_gdf_mesh(path)
    validate_symmetry(mesh.symmetry_flags, "none")
    # Compare at the actual AQWA COOR resolution, including panel winding.
    nodes = [tuple(float(_fmt_coord(x)) for x in vertex) for vertex in mesh.vertices]
    return _signature(
        [[nodes[i] for i in dict.fromkeys(panel)] for panel in mesh.panels]
    )


def _aqwa_structure(path: Path) -> dict[str, Any]:
    """Read one AQWA-LINE structure's meshes, lids and restraints from a DAT file.

    Aqwa Reference Manual 2025 R1 §§4.1 and 6.8 put FIXD in JOB columns
    17–20 or Deck 2 columns 7–10. Either fixes all six freedoms here.
    Only FIDP damping is supported by the paired reader.
    """
    lines = active_records(path.read_text(encoding="utf-8").splitlines())
    nodes = {}
    groups: dict[int, list] = {}
    group = factor = gap = None
    fixed = False
    for line in lines:
        if line.startswith("JOB"):
            fixed |= line[16:20] == "FIXD"
        elif line[6:10] in {"FIDD", "AIDD", "AIDP"}:
            raise ValueError(f"Unsupported AQWA damping record {line[6:10]}")
        elif line[6:10] == "FIXD":
            fixed = True
        elif line.startswith("     1") and line[6:11].strip().isdigit():
            nodes[int(line[6:11])] = tuple(
                float(line[i : i + 10]) for i in (20, 30, 40)
            )
        elif line[6:10] == "VLID":
            group = int(line[15:20])
            params = dict(re.findall(r"(DAMP|GAP)=([^, )]+)", line[20:]))
            factor, gap = float(params["DAMP"]), float(params["GAP"])
        elif line[6:15] in ("QPPL DIFF", "TPPL DIFF"):
            indices = re.findall(r"\(\s*(\d+)\)", line[20:])[1:]
            groups.setdefault(int(line[15:20]), []).append(
                [nodes[int(i)] for i in indices]
            )
    lid_panels = groups.pop(group, []) if group is not None else []
    return {
        "fixed_dofs": [fixed] * 6,
        "hull": _signature([panel for panels in groups.values() for panel in panels]),
        "interior_panels": any(line[6:10] == "ILID" for line in lines),
        "damping_lid": group is not None,
        "lid_mesh": _signature(lid_panels) if group is not None else None,
        "damping_factor": factor,
        "gap_m": gap,
    }


def _aqwa(path: Path) -> dict[str, Any]:
    """Read a single SI DAT file with unambiguous matrix rows about the mass centre."""
    basis = read_aqwa_basis(path)
    if basis.fidp_error:
        raise ValueError(basis.fidp_error)
    # NASF disables additional structural stiffness (AQWA §§11.7.1, 29.3.3).
    stiffness = None if "NASF" in basis.options else basis.additional_stiffness
    return {
        **_aqwa_structure(path),
        # Read back any extra linear forces in N and moments in N m, about
        # the mass centre.
        "external_stiffness": stiffness or np.zeros((6, 6)).tolist(),
        "external_damping": basis.additional_damping or np.zeros((6, 6)).tolist(),
        "gravity_m_s2": basis.gravity,
        "mass_kg": basis.mass,
        "centre_of_gravity_m": basis.centre_of_gravity,
        "waterline_z_m": basis.waterline_z,
        # PMAS at node 98000 fixes this origin; only OrcaWave's origin is read back.
        "inertia_origin": "Centre of mass",
        "inertia_kg_m2": basis.inertia,
        "radii_of_gyration_m": basis.radii_of_gyration,
        "water_depth_m": basis.water_depth,
        "water_density_kg_m3": basis.water_density,
        "periods_s": sorted(rad_per_s_to_period_s(w) for w in basis.frequencies_rad_s),
        "headings_deg": sorted(set(h % 360 for h in basis.headings_deg)),
    }


def _orcawave(path: Path) -> dict[str, Any]:
    """Read a single SI body with three finite mass-centre coordinates in metres."""
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    (body,) = data["Bodies"]
    lid = data["HasResonanceDampingLid"]
    if (
        data["UnitsSystem"] != "SI"
        or data["WavesReferredToBy"] != "period (s)"
        or body["BodyMeshFormat"] != "Wamit gdf"
        or body["BodyMeshLengthUnits"] != "m"
        or body["BodyMeshSymmetry"] != "None"
        or any(body["BodyMeshPosition"])
        or any(body["BodyMeshAttitude"])
        or (
            lid
            and (
                data["DampingLidMeshLengthUnits"] != "m"
                or data["DampingLidMeshFormat"] != "Wamit gdf"
            )
        )
    ):
        raise ValueError(
            "Expected SI periods and full metre meshes in the global frame"
        )
    tensor = body["BodyInertiaTensorRx, BodyInertiaTensorRy, BodyInertiaTensorRz"]
    mass = body.get("BodyMass")
    if type(mass) not in (int, float) or not math.isfinite(mass) or mass <= 0:
        raise ValueError("BodyMass must be finite and positive")
    centre = validate.finite_values("BodyCentreOfMass", body.get("BodyCentreOfMass"))
    if centre.shape != (3,):
        raise ValueError("BodyCentreOfMass must have three coordinates")

    axes = ("x", "y", "z", "Rx", "Ry", "Rz")

    def external(kind: str) -> list[list[float]]:
        """Read a finite 6×6 stiffness or damping matrix at a proven common origin."""
        prefix = f"BodyExternal{kind}Matrix"
        key = ", ".join(prefix + axis for axis in axes)
        matrix = validate.finite_values(prefix, body.get(key))
        if matrix.shape != (6, 6):
            raise ValueError(f"{prefix} must be 6×6")
        origin = body.get(prefix + "OriginType")
        # A zero matrix adds no load at any origin. Never infer a user origin.
        common = origin == ORCAWAVE_ORIGINS["centre_of_mass"] or (
            origin == ORCAWAVE_ORIGINS["body_origin"] and not centre.any()
        )
        if matrix.any() and not common:
            raise ValueError(f"{prefix}OriginType must establish the mass centre")
        with np.errstate(over="ignore"):
            return validate.finite_values(prefix, matrix / ORCAWAVE_PER_CANONICAL).tolist()

    if not np.array_equal(tensor, np.transpose(tensor)):
        raise ValueError("Expected a symmetric OrcaWave inertia tensor")
    return {
        "hull": _gdf_signature(path.parent / body["BodyMeshFileName"]),
        "interior_panels": body["BodyAddInteriorSurfacePanels"],
        "damping_lid": lid,
        "lid_mesh": _gdf_signature(path.parent / data["DampingLidMeshFileName"])
        if lid
        else None,
        "damping_factor": data["DampingFactorEpsilon"] if lid else None,
        "fixed_dofs": [body["BodyFixedDOF" + axis] for axis in axes],
        "external_stiffness": external("Stiffness"),
        "external_damping": external("Damping"),
        "gravity_m_s2": ORCAWAVE_SI_GRAVITY_M_S2,
        "mass_kg": tonnes_to_kg(mass),
        "centre_of_gravity_m": centre.tolist(),
        "waterline_z_m": 0.0,
        "inertia_origin": body["BodyInertiaTensorOriginType"],
        "inertia_kg_m2": [
            inertia_t_m2_to_kg_m2(tensor[i][j]) for i in range(3) for j in range(i, 3)
        ],
        "radii_of_gyration_m": [math.sqrt(tensor[i][i] / mass) for i in range(3)],
        "water_depth_m": data["WaterDepth"],
        "water_density_kg_m3": density_t_m3_to_kg_m3(data["WaterDensity"]),
        "periods_s": sorted(data["PeriodOrFrequency"]),
        "headings_deg": sorted(h % 360 for h in data["WaveHeading"]),
    }


def compare_models(aqwa: Path, orcawave: Path) -> dict[str, Any]:
    """Diff the paired writer's native settings in SI, normalizing T = 2 pi / omega.

    HRTZ and DIRN have six significant digits. The ten-column compact tensor
    fields retain at least five for ordinary vessel inertias in kg m².
    A matching factor means numerical agreement only. AQWA uses GAP to tune
    damping and OrcaWave applies constant epsilon (OrcaWave Help, Data / Damping lid).
    """
    aq = _aqwa(Path(aqwa))
    ow = _orcawave(Path(orcawave))
    gap = aq.pop("gap_m")
    differences = []
    for key, value in aq.items():
        other = ow[key]
        if value is None or other is None or isinstance(value, (dict, str, bool)):
            match = value == other
        else:
            tolerance = (
                5.1e-5 if key in ("inertia_kg_m2", "radii_of_gyration_m") else 5.1e-6
            )
            match = np.shape(value) == np.shape(other) and np.allclose(
                value,
                other,
                rtol=tolerance,
                atol=0,
            )
        if not match:
            differences.append(key)
    return {
        "consistent": not differences,
        "differences": differences,
        "aqwa": aq,
        "orcawave": ow,
        "aqwa_gap_m": gap,
        "assumed": dict(ASSUMED_VALUES),
        "lid_note": "AQWA tunes DAMP using GAP. OrcaWave uses constant epsilon."
        if gap
        else None,
    }
