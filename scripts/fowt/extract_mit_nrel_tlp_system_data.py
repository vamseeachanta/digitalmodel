"""Extract the MIT/NREL tension-leg platform mass properties and mooring geometry for the generator.

    python scripts/fowt/extract_mit_nrel_tlp_system_data.py <raw_dir> <output_folder>

Writes ``system.yml`` into ``output_folder``: the rigid whole-system mass,
centre of gravity and inertia (platform, tower, nacelle and rotor from the
ElastoDyn inputs, aggregated by ``extract_oc3_system_data.py``), the centre of
buoyancy of the HydroDyn member geometry, the eight fairleads and anchors of
the MAP input (tendons), and the nominal hull length. With ``basis.yml`` and
``generator_data.yml`` of the same folder it is the input of
``digitalmodel.floating_wind.mit_nrel_tlp_orcaflex_spec``.

Source: OpenFAST/r-test at the pinned revision (Apache-2.0), case
5MW_TLP_DLL_WTurb_WavesIrr_WavesMulti: ElastoDyn, ElastoDyn tower, blade, HydroDyn
and MAP inputs. The definition report was not read; no value here is taken
from it.

``raw_dir`` holds the r-test files under their base names. Their SHA-256
digests are verified against the pinned values before parsing; any other
bytes are refused.
"""
from __future__ import annotations

import hashlib
import importlib.util
import sys
from pathlib import Path

import yaml

_OC3_PATH = Path(__file__).with_name("extract_oc3_system_data.py")
_spec = importlib.util.spec_from_file_location("extract_oc3_system_data", _OC3_PATH)
oc3 = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(oc3)

COMMIT = oc3.COMMIT
R = oc3.R
CASE = "glue-codes/openfast/5MW_TLP_DLL_WTurb_WavesIrr_WavesMulti/"
FILES = {
    "elastodyn": CASE + "NRELOffshrBsline5MW_MIT_NREL_TLP_ElastoDyn.dat",
    "tower": CASE + "NRELOffshrBsline5MW_MIT_NREL_TLP_ElastoDyn_Tower.dat",
    "blade": "glue-codes/openfast/5MW_Baseline/NRELOffshrBsline5MW_Blade.dat",
    "hydrodyn": CASE + "NRELOffshrBsline5MW_MIT_NREL_TLP_HydroDyn.dat",
    "map": CASE + "NRELOffshrBsline5MW_MIT_NREL_TLP_MAP.dat",
}
# Expected bytes at COMMIT, pinned independently of the generated output and
# verified before any file is parsed. The blade file is the one pinned in
# extract_oc4_generator_data.py; the HydroDyn file is the one pinned in
# extract_wamit_platform_generator_data.py.
EXPECTED_SHA256 = {
    "elastodyn": "72006a300d175a748a87cd044cbf2afc18d5145a77235dd90d7dac91a973f22e",
    "tower": "f16110d74875e2df43c4f0d6ff019f5ed66b90ad88c2bd58654c6159072b726e",
    "blade": "615b5352843f118e85c02616f8a0ae401e34c1df07d6dd3ed6f77bdd3d4198b5",
    "hydrodyn": "88d808ad35afd527fdc2cf1e078e32b7e46826c6792329f3d9b410130aaa1683",
    "map": "c48bad0f7a5871fd5abe253319971fa68fe98673f11c549b09d210c1616c6ea0",
}
DEPTH = 200.0  # basis.yml environment.water_depth (.fst WtrDpth); MAP anchor z is 'depth'


def src(key: str, where: str) -> str:
    return f"{R}; {FILES[key]}; {where}; commit {COMMIT}"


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
    fairleads, anchors_xy, angles = oc3.mooring_geometry(names["map"])
    base_diameter = max(d for _, _, d, _ in geometry)
    azimuths = ", ".join(f"{a:g}" for a in angles)
    return {
        "description": "Rigid whole-system mass properties, centre of buoyancy and mooring "
                       "geometry of the NREL 5 MW turbine on the MIT/NREL tension-leg platform, read or "
                       "derived from the OpenFAST regression-test inputs.",
        "reference_commit": COMMIT,
        "retrieved": "2026-12-26",
        "extraction": "scripts/fowt/extract_mit_nrel_tlp_system_data.py",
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
                            f"member volume {volume:.4f} m^3, against PtfmVol0 12179.6 m^3")),
        "fairleads": oc3.item(
            fairleads, "m",
            src("map", "node 2 (Vessel) of line 1, rotated about z by 'repeat' to azimuths "
                       f"{azimuths} degree (two tendons at each azimuth)")),
        "anchors": oc3.item(
            [xy + [-DEPTH] for xy in anchors_xy], "m",
            src("map", "node 1 (fix) of line 1 at 'depth' (WtrDpth 200 m), rotated to "
                       f"azimuths {azimuths} degree")),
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
