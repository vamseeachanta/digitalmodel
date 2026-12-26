"""Extract the ITI Energy barge mass properties and mooring geometry for the generator.

    python scripts/fowt/extract_iti_barge_system_data.py <raw_dir> <output_folder>

Writes ``system.yml`` into ``output_folder``: the rigid whole-system mass,
centre of gravity and inertia (platform, tower, nacelle and rotor from the
ElastoDyn inputs, aggregated by ``extract_oc3_system_data.py``), the centre of
buoyancy of the HydroDyn member geometry, the eight fairleads and anchors of
the MAP input, and the nominal hull length. With ``basis.yml`` and
``generator_data.yml`` of the same folder it is the input of
``digitalmodel.floating_wind.iti_barge_orcaflex_spec``.

Source: OpenFAST/r-test at the pinned revision (Apache-2.0), case
5MW_ITIBarge_DLL_WTurb_WavesIrr: ElastoDyn, ElastoDyn tower, blade, HydroDyn
and MAP inputs. The definition report was not read; no value here is taken
from it.

``raw_dir`` holds the r-test files under their base names. Their SHA-256
digests are verified against the pinned values before parsing; any other
bytes are refused.
"""
from __future__ import annotations

import hashlib
import importlib.util
import math
import sys
from pathlib import Path

import yaml

_OC3_PATH = Path(__file__).with_name("extract_oc3_system_data.py")
_spec = importlib.util.spec_from_file_location("extract_oc3_system_data", _OC3_PATH)
oc3 = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(oc3)

COMMIT = oc3.COMMIT
R = oc3.R
CASE = "glue-codes/openfast/5MW_ITIBarge_DLL_WTurb_WavesIrr/"
FILES = {
    "elastodyn": CASE + "NRELOffshrBsline5MW_ITIBarge4_ElastoDyn.dat",
    "tower": CASE + "NRELOffshrBsline5MW_ITIBarge4_ElastoDyn_Tower.dat",
    "blade": "glue-codes/openfast/5MW_Baseline/NRELOffshrBsline5MW_Blade.dat",
    "hydrodyn": CASE + "NRELOffshrBsline5MW_ITIBarge4_HydroDyn.dat",
    "map": CASE + "NRELOffshrBsline5MW_ITIBarge4_MAP.dat",
}
# Expected bytes at COMMIT, pinned independently of the generated output and
# verified before any file is parsed. The blade file is the one pinned in
# extract_oc4_generator_data.py; the HydroDyn file is the one pinned in
# extract_wamit_platform_generator_data.py.
EXPECTED_SHA256 = {
    "elastodyn": "7a99787c90895eddab26e83e15feaa068c8265d1250d88a325e40b669aea38ba",
    "tower": "a59234011910f31093c4438b75cd0a62028768fcb70ed5c36d5ce95d6c800dcf",
    "blade": "615b5352843f118e85c02616f8a0ae401e34c1df07d6dd3ed6f77bdd3d4198b5",
    "hydrodyn": "a2a09288842e9adf3229c96feaee95d1a819f11b16da6aa9b90ac18a0b76fe92",
    "map": "04e8b857b7f0302a60ac21c1169ac3f1b5663c7a15f43a14948c98c3257bf64b",
}
DEPTH = 150.0  # basis.yml environment.water_depth (.fst WtrDpth); MAP anchor z is 'depth'


def src(key: str, where: str) -> str:
    return f"{R}; {FILES[key]}; {where}; commit {COMMIT}"


def mooring_geometry(path: Path) -> tuple[list[list[float]], list[list[float]], list[float]]:
    """Fairleads and anchors of lines 1 and 2 and their 'repeat' copies (rotations about z).

    Returns the points sorted by azimuth of the anchor, line 1 before line 2 at
    each repeat angle.
    """
    lines = oc3.text(path)
    nodes = {int(p[0]): p for p in (line.split() for line in lines)
             if len(p) >= 5 and p[0].isdigit() and p[1] in ("fix", "Vessel")}
    repeat = next(line.split()[1:] for line in lines if line.startswith("repeat"))
    angles = sorted([0.0] + [float(a) for a in repeat])
    pairs = []
    for anchor_id, fair_id in ((1, 2), (3, 4)):
        anchor, fair = nodes[anchor_id], nodes[fair_id]
        if anchor[1] != "fix" or fair[1] != "Vessel" or anchor[4] != "depth":
            raise ValueError("MAP node layout differs from the pinned file")
        pairs.append(((float(anchor[2]), float(anchor[3])),
                      (float(fair[2]), float(fair[3]), float(fair[4]))))

    def turn(x: float, y: float, a: float) -> list[float]:
        c, s = math.cos(math.radians(a)), math.sin(math.radians(a))
        return [x * c - y * s, x * s + y * c]

    fairleads, anchors = [], []
    for a in angles:
        for (ax, ay), (fx, fy, fz) in pairs:
            fairleads.append(turn(fx, fy, a) + [fz])
            anchors.append(turn(ax, ay, a))
    return fairleads, anchors, angles


def build(raw: Path) -> dict:
    names = {k: raw / Path(v).name for k, v in FILES.items()}
    digests = {k: hashlib.sha256(p.read_bytes()).hexdigest() for k, p in names.items()}
    for key, digest in digests.items():
        if digest != EXPECTED_SHA256[key]:
            raise ValueError(f"source digest mismatch: {names[key].name}")
    parts = oc3.components(raw, FILES)
    system = oc3.aggregate(parts)
    agg_src = ("aggregation of the components listed under system.components; "
               "M=sum(m), CG=sum(m r)/M, I_CG=sum(I_i + m_i((d.d)I - d d^T))")
    geometry = oc3.members(names["hydrodyn"])
    volume, z_b = oc3.submerged_centroid(geometry)
    fairleads, anchors_xy, angles = mooring_geometry(names["map"])
    base_diameter = max(d for _, _, d, _ in geometry)
    azimuths = ", ".join(f"{a:g}" for a in angles)
    return {
        "description": "Rigid whole-system mass properties, centre of buoyancy and mooring "
                       "geometry of the NREL 5 MW turbine on the ITI Energy barge, read or "
                       "derived from the OpenFAST regression-test inputs.",
        "reference_commit": COMMIT,
        "retrieved": "2026-12-26",
        "extraction": "scripts/fowt/extract_iti_barge_system_data.py",
        "source_sha256": {FILES[k]: digest for k, digest in digests.items()},
        "system": {
            "mass": oc3.item(system["mass"], "kg", agg_src),
            "center_of_gravity": oc3.item(system["centre"].tolist(), "m", agg_src),
            "inertia_cg": oc3.item(system["inertia"].tolist(), "kg m^2", agg_src),
            "components": parts,
        },
        "center_of_buoyancy": oc3.item(
            [0.0, 0.0, z_b], "m",
            src("hydrodyn", "derived: centroid of the member cylinder below SWL (MEMBER JOINTS, "
                            "CYLINDRICAL MEMBER CROSS-SECTION PROPERTIES and MEMBERS tables); "
                            f"member volume {volume:.4f} m^3, against PtfmVol0 6000 m^3: the "
                            "difference is not established")),
        "fairleads": oc3.item(
            fairleads, "m",
            src("map", "nodes 2 and 4 (Vessel) of lines 1 and 2, rotated about z by 'repeat' "
                       f"to azimuths {azimuths} degree")),
        "anchors": oc3.item(
            [xy + [-DEPTH] for xy in anchors_xy], "m",
            src("map", "nodes 1 and 3 (fix) of lines 1 and 2 at 'depth' (WtrDpth 150 m), "
                       f"rotated to azimuths {azimuths} degree")),
        "hull_length": oc3.item(
            base_diameter, "m",
            src("hydrodyn", "member diameter (PropD of set 1), used as the nominal VesselType "
                            "length")),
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
