"""Extract the OC3-Hywind spar mass properties and mooring geometry for the generator.

    python scripts/fowt/extract_oc3_system_data.py <raw_dir> <output_folder>

Writes ``system.yml`` into ``output_folder``: the rigid whole-system mass,
centre of gravity and inertia (platform, tower, nacelle and rotor from the
ElastoDyn inputs, aggregated as in ``extract_oc4_generator_data.py``), the
centre of buoyancy of the HydroDyn member geometry, the three fairleads and
anchors of the MAP input, and the nominal hull length. With ``basis.yml`` and
``generator_data.yml`` of the same folder it is the input of
``digitalmodel.floating_wind.oc3_orcaflex_spec``.

Source: OpenFAST/r-test at the pinned revision (Apache-2.0), case
5MW_OC3Spar_DLL_WTurb_WavesIrr: ElastoDyn, ElastoDyn tower, blade, HydroDyn
and MAP inputs. The definition report (Jonkman 2010, NREL/TP-500-47535) was
not read; no value here is taken from it.

``raw_dir`` holds the r-test files under their base names. Their SHA-256
digests are verified against the pinned values before parsing; any other
bytes are refused.
"""
from __future__ import annotations

import hashlib
import math
import sys
from pathlib import Path

import numpy as np
import yaml

from digitalmodel.common.validate import finite_values, positive

COMMIT = "dd5feaaaa500ba7283140107806300d551cff0a7"
R = "OpenFAST/r-test"
CASE = "glue-codes/openfast/5MW_OC3Spar_DLL_WTurb_WavesIrr/"
FILES = {
    "elastodyn": CASE + "NRELOffshrBsline5MW_OC3Hywind_ElastoDyn.dat",
    "tower": CASE + "NRELOffshrBsline5MW_OC3Hywind_ElastoDyn_Tower.dat",
    "blade": "glue-codes/openfast/5MW_Baseline/NRELOffshrBsline5MW_Blade.dat",
    "hydrodyn": CASE + "NRELOffshrBsline5MW_OC3Hywind_HydroDyn.dat",
    "map": CASE + "NRELOffshrBsline5MW_OC3Hywind_MAP.dat",
}
# Expected bytes at COMMIT, pinned independently of the generated output;
# verified before any file is parsed. The blade file is the one pinned in
# extract_oc4_generator_data.py.
EXPECTED_SHA256 = {
    "elastodyn": "bdc48c95b6f756aaadcd53960a01f0f4eb61a7050979f9b607d15597de5d4c02",
    "tower": "1fdf3f5a047e439a37e042ef739d410946c51c50485863971404cd348722cd85",
    "blade": "615b5352843f118e85c02616f8a0ae401e34c1df07d6dd3ed6f77bdd3d4198b5",
    "hydrodyn": "833f81437077c99f0a2f7de1fc8d821919803086e601a83e0167798dc8326f11",
    "map": "504383bc34f40c4655f6499153797a23f1b9ff107279edeb4fe400091f200422",
}
# NumPy 2 renamed trapz to trapezoid; support both.
_trapezoid = getattr(np, "trapezoid", None) or np.trapz


def src(key: str, where: str) -> str:
    return f"{R}; {FILES[key]}; {where}; commit {COMMIT}"


def item(value, unit: str, source: str) -> dict:
    return {"value": value, "unit": unit, "source": source}


def text(path: Path) -> list[str]:
    return path.read_text(encoding="utf-8").split("\n")


def value(path: Path, label: str) -> float:
    for line in text(path):
        parts = line.split()
        if len(parts) > 1 and parts[1] == label:
            return float(parts[0])
    raise KeyError(label)


def table(path: Path, header_word: str, columns: int) -> np.ndarray:
    lines = text(path)
    start = next(k for k, line in enumerate(lines) if header_word in line.split())
    rows = []
    for line in lines[start + 2:]:
        parts = line.split()
        try:
            rows.append([float(x) for x in parts[:columns]])
        except ValueError:
            break
        if len(parts) < columns:
            break
    return np.array(rows)


def parallel(mass: float, centre: np.ndarray, inertia: np.ndarray, about: np.ndarray) -> np.ndarray:
    """Shift a central inertia tensor to parallel axes through ``about``.

    Mass is positive and finite (kg). Centre and about are finite real
    3-vectors (m), and inertia is a finite real 3 by 3 tensor (kg m²).
    """
    try:
        mass = positive("mass", mass)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc
    centre = finite_values("centre", centre)
    about = finite_values("about", about)
    inertia = finite_values("inertia", inertia)
    if centre.shape != (3,) or about.shape != (3,):
        raise ValueError("centre and about must each have three coordinates")
    if inertia.shape != (3, 3):
        raise ValueError("inertia must be a 3 by 3 tensor")

    # Subtracting the axial square from a rounded dot product loses small
    # transverse shifts and depends on whether the dot product uses FMA.
    x, y, z = centre - about
    shift = np.array([
        [y * y + z * z, -x * y, -x * z],
        [-x * y, x * x + z * z, -y * z],
        [-x * z, -y * z, x * x + y * y],
    ])
    return inertia + mass * shift


def components(raw: Path, files: dict[str, str] | None = None) -> list[dict]:
    """Platform, tower, nacelle and rotor as rigid parts in platform axes (SWL origin).

    Tower, nacelle and rotor follow the method of extract_oc4_generator_data.py.
    ``files`` maps ``elastodyn``, ``tower`` and ``blade`` to r-test paths; the
    default is the OC3 case.
    """
    files = files or FILES

    def src(key: str, where: str) -> str:
        return f"{R}; {files[key]}; {where}; commit {COMMIT}"

    ed = raw / Path(files["elastodyn"]).name
    top = value(ed, "TowerHt")
    base = value(ed, "TowerBsHt")
    tw = table(raw / Path(files["tower"]).name, "HtFract", 2)
    adjust_tower = value(raw / Path(files["tower"]).name, "AdjTwMa")
    z = base + tw[:, 0] * (top - base)
    density_tower = tw[:, 1] * adjust_tower
    tower_mass = float(_trapezoid(density_tower, z))
    tower_zc = float(_trapezoid(density_tower * z, z) / tower_mass)
    tower_iyy = float(_trapezoid(density_tower * (z - tower_zc) ** 2, z))
    bl = table(raw / Path(files["blade"]).name, "BlFract", 3)
    tip, hub_r = value(ed, "TipRad"), value(ed, "HubRad")
    adjust = value(raw / Path(files["blade"]).name, "AdjBlMs")
    span = bl[:, 0] * (tip - hub_r)
    radius = hub_r + span
    density = bl[:, 2] * adjust
    blade_mass = float(_trapezoid(density, span))
    blade_first = float(_trapezoid(density * radius, span))
    blade_second = float(_trapezoid(density * radius ** 2, span))
    tilt = math.radians(abs(value(ed, "ShftTilt")))
    cone = math.radians(abs(value(ed, "PreCone(1)")))
    overhang = value(ed, "OverHang")
    apex = np.array([overhang * math.cos(tilt), 0.0,
                     top + value(ed, "Twr2Shft") + abs(overhang) * math.sin(tilt)])
    hub_mass = value(ed, "HubMass")
    rotor_mass = hub_mass + 3 * blade_mass
    shift = 3 * blade_mass * (blade_first / blade_mass) * math.sin(cone) / rotor_mass
    upwind = np.array([-math.cos(tilt), 0.0, math.sin(tilt)])
    rotor_centre = apex + shift * upwind
    polar = value(ed, "HubIner") + 3 * blade_second * math.cos(cone) ** 2
    nac_mass = value(ed, "NacMass")
    nac_centre = np.array([value(ed, "NacCMxn"), 0.0, top + value(ed, "NacCMzn")])
    nac_izz = value(ed, "NacYIner") - nac_mass * value(ed, "NacCMxn") ** 2
    rx, ry, rz = (value(ed, k) for k in ("PtfmRIner", "PtfmPIner", "PtfmYIner"))
    return [
        {"name": "platform including ballast", "mass": value(ed, "PtfmMass"),
         "centre": [value(ed, "PtfmCMxt"), value(ed, "PtfmCMyt"), value(ed, "PtfmCMzt")],
         "inertia": [[rx, 0, 0], [0, ry, 0], [0, 0, rz]],
         "source": src("elastodyn", "PtfmMass, PtfmCMxt, PtfmCMyt, PtfmCMzt, PtfmRIner, "
                                    "PtfmPIner, PtfmYIner. PtfmXYIner, PtfmYZIner and "
                                    "PtfmXZIner are zero")},
        {"name": "tower", "mass": tower_mass, "centre": [0.0, 0.0, tower_zc],
         "inertia": [[tower_iyy, 0, 0], [0, tower_iyy, 0], [0, 0, 0.0]],
         "source": src("tower", "AdjTwMa x HtFract,TMassDen integrated between TowerBsHt and "
                                "TowerHt; torsional inertia neglected")},
        {"name": "nacelle", "mass": nac_mass, "centre": nac_centre.tolist(),
         "inertia": [[nac_izz, 0, 0], [0, nac_izz, 0], [0, 0, nac_izz]],
         "source": src("elastodyn", "NacMass,NacCMxn,NacCMzn,NacYIner; Izz about the nacelle "
                                    "centre from NacYIner by the parallel-axis theorem; Ixx and "
                                    "Iyy are not given and are assumed equal to Izz")},
        {"name": "rotor (hub and three blades)", "mass": rotor_mass,
         "centre": rotor_centre.tolist(),
         "inertia": [[polar, 0, 0], [0, polar / 2, 0], [0, 0, polar / 2]],
         "source": src("elastodyn", "HubMass,HubIner,OverHang,Twr2Shft,ShftTilt,PreCone,TipRad,"
                                    "HubRad; blade BMassDen x AdjBlMs integrated; transverse "
                                    "inertia taken as half the polar inertia (three-blade rotor); "
                                    "tilt rotation of the tensor neglected")},
    ]


def aggregate(parts: list[dict]) -> dict:
    """Combine a nonempty list of parts with mass, centre and inertia as in parallel."""
    if not isinstance(parts, list) or not parts:
        raise ValueError("parts must be a nonempty list")
    validated = []
    for part in parts:
        if not isinstance(part, dict) or not {"mass", "centre", "inertia"} <= part.keys():
            raise ValueError("each part requires mass, centre and inertia")
        try:
            m = positive("mass", part["mass"])
        except TypeError as exc:
            raise ValueError(str(exc)) from exc
        position = finite_values("centre", part["centre"])
        if position.shape != (3,):
            raise ValueError("centre must have three coordinates")
        validated.append((m, position, part["inertia"]))
    mass = math.fsum(m for m, _, _ in validated)
    centre = sum(m * r for m, r, _ in validated) / mass
    inertia = sum(parallel(m, r, tensor, centre) for m, r, tensor in validated)
    # Round the system diagonals once, after summation, to 10^-6 kg m²
    # for reproducible YAML across the three platform extractors.
    for axis in range(3):
        inertia[axis, axis] = round(float(inertia[axis, axis]), 6)
    return {"mass": mass, "centre": centre, "inertia": inertia}


def members(path: Path) -> list[tuple[float, float, float, float]]:
    """(z1, z2, d1, d2) of each HydroDyn member, from the joint and property tables."""
    joints = {int(r[0]): float(r[3]) for r in table(path, "JointID", 4)}
    props = {int(r[0]): float(r[1]) for r in table(path, "PropSetID", 2)}
    rows = table(path, "MJointID1", 5)
    return [(joints[int(r[1])], joints[int(r[2])], props[int(r[3])], props[int(r[4])])
            for r in rows]


def submerged_centroid(parts: list[tuple[float, float, float, float]]) -> tuple[float, float]:
    """Volume and centroid z of the frusta below z = 0 (diameters linear in z)."""
    volume = moment = 0.0
    for z1, z2, d1, d2 in parts:
        lo, hi = min(z1, z2), min(max(z1, z2), 0.0)
        if hi <= lo:
            continue
        slope = (d2 - d1) / (z2 - z1)
        r1 = (d1 + slope * (lo - z1)) / 2
        r2 = (d1 + slope * (hi - z1)) / 2
        h = hi - lo
        v = math.pi * h * (r1 * r1 + r1 * r2 + r2 * r2) / 3
        zc = lo + h * (r1 * r1 + 2 * r1 * r2 + 3 * r2 * r2) / (4 * (r1 * r1 + r1 * r2 + r2 * r2))
        volume += v
        moment += v * zc
    return volume, moment / volume


def mooring_geometry(path: Path) -> tuple[list[list[float]], list[list[float]], list[float]]:
    """Fairleads and anchors of line 1 and its 'repeat' copies (rotations about z)."""
    nodes = {int(p[0]): p for p in (line.split() for line in text(path))
             if len(p) >= 5 and p[0].isdigit() and p[1] in ("fix", "Vessel")}
    repeat = next(line.split()[1:] for line in text(path) if line.startswith("repeat"))
    angles = [0.0] + [float(a) for a in repeat]
    anchor, fair = nodes[1], nodes[2]
    if anchor[1] != "fix" or fair[1] != "Vessel" or anchor[4] != "depth":
        raise ValueError("MAP node layout differs from the pinned file")
    ax, ay = float(anchor[2]), float(anchor[3])
    fx, fy, fz = float(fair[2]), float(fair[3]), float(fair[4])

    def turn(x: float, y: float, a: float) -> list[float]:
        c, s = math.cos(math.radians(a)), math.sin(math.radians(a))
        return [x * c - y * s, x * s + y * c]

    angles.sort()
    fairleads = [turn(fx, fy, a) + [fz] for a in angles]
    anchors = [turn(ax, ay, a) for a in angles]
    return fairleads, anchors, angles


def build(raw: Path) -> dict:
    names = {k: raw / Path(v).name for k, v in FILES.items()}
    digests = {k: hashlib.sha256(p.read_bytes()).hexdigest() for k, p in names.items()}
    for key, digest in digests.items():
        if digest != EXPECTED_SHA256[key]:
            raise ValueError(f"source digest mismatch: {names[key].name}")
    parts = components(raw)
    system = aggregate(parts)
    agg_src = ("aggregation of the components listed under system.components; "
               "M=sum(m), CG=sum(m r)/M, I_CG=sum(I_i + m_i((d.d)I - d d^T))")
    geometry = members(names["hydrodyn"])
    volume, z_b = submerged_centroid(geometry)
    fairleads, anchors_xy, angles = mooring_geometry(names["map"])
    depth = 320.0  # basis.yml environment.water_depth (.fst WtrDpth); MAP anchor z is 'depth'
    base_diameter = max(d for _, _, d, _ in geometry)
    azimuths = ", ".join(f"{a:g}" for a in angles)
    return {
        "description": "Rigid whole-system mass properties, centre of buoyancy and mooring "
                       "geometry of the NREL 5 MW turbine on the OC3-Hywind spar, read or "
                       "derived from the OpenFAST regression-test inputs.",
        "reference_commit": COMMIT,
        "retrieved": "2026-12-25",
        "extraction": "scripts/fowt/extract_oc3_system_data.py",
        "source_sha256": {FILES[k]: digest for k, digest in digests.items()},
        "system": {
            "mass": item(system["mass"], "kg", agg_src),
            "center_of_gravity": item(system["centre"].tolist(), "m", agg_src),
            "inertia_cg": item(system["inertia"].tolist(), "kg m^2", agg_src),
            "components": parts,
        },
        "center_of_buoyancy": item(
            [0.0, 0.0, z_b], "m",
            src("hydrodyn", "derived: centroid of the member frusta below SWL (MEMBER JOINTS, "
                            "CYLINDRICAL MEMBER CROSS-SECTION PROPERTIES and MEMBERS tables); "
                            f"frusta volume {volume:.4f} m^3")),
        "fairleads": item(
            fairleads, "m",
            src("map", f"node 2 (Vessel) of line 1, rotated about z by 'repeat' to azimuths "
                       f"{azimuths} degree")),
        "anchors": item(
            [xy + [-depth] for xy in anchors_xy], "m",
            src("map", f"node 1 (fix) of line 1 at 'depth' (WtrDpth 320 m), rotated to azimuths "
                       f"{azimuths} degree")),
        "hull_length": item(
            base_diameter, "m",
            src("hydrodyn", "largest member diameter (PropD of set 1), used as the nominal "
                            "VesselType length")),
    }


def main(argv: list[str]) -> int:
    raw, out = Path(argv[1]), Path(argv[2])
    data = build(raw)
    out.mkdir(parents=True, exist_ok=True)
    (out / "system.yml").write_text(yaml.safe_dump(data, sort_keys=False, width=100),
                                    encoding="utf-8", newline="\n")
    return 0


if __name__ == "__main__":
    raise SystemExit(main(sys.argv))
