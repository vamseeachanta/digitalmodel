"""Build the JBC OpenFOAM cases with the arbitrary-hull builders.

    uv run --no-project --python 3.11 --no-sources --with 'wkhtmltopdf==0.2' --with-editable '.[test]' \
        python scripts/cfd/jbc/build_jbc_cases.py --stl-dir STL_DIR --out CASES_DIR

Cases (Tokyo 2015 JBC, model scale 1:40, Fr 0.142, Re 7.46e6):

* ``vof_{coarse,medium,fine}``: interFoam LTS, hull fixed at the case 1.1a
  measured sinkage and trim, base cell sizes in a constant ratio of sqrt(2)
  (the three-grid study). The medium grid is the builder's own default level.
* ``double_body``: simpleFoam, static even keel at the design draft, symmetry
  plane at the waterline; gives the form factor.

Reference area is the published S0 (0.2494 Lpp^2); the generated surface's own
area is a diagnostic in ``hull_stl_repair.json``.
"""
from __future__ import annotations

import argparse
import json
import math
from pathlib import Path

from digitalmodel.solvers.openfoam import jbc_reference as jr
from digitalmodel.solvers.openfoam.hull_case import HullCaseConfig, build_hull_case
from digitalmodel.solvers.openfoam.hull_case_regions import SurfaceRegion
from digitalmodel.solvers.openfoam.hull_double_body import (
    DoubleBodyCaseConfig,
    build_double_body_case,
)
from digitalmodel.solvers.openfoam.hull_manifest import HullManifest

#: Medium is the builder default (Lpp / BACKGROUND_CELLS_PER_LPP = 1.111 m).
MEDIUM_BASE_M = 7.0 / 6.3
RATIO = math.sqrt(2.0)
GRIDS = {"fine": MEDIUM_BASE_M, "medium": MEDIUM_BASE_M * RATIO,
         "coarse": MEDIUM_BASE_M * RATIO**2}
#: Boss: 41.4 mm diameter; three cells across it at the hull's in-plane size.
BOSS_LEVEL = (3, 3)


def manifest(stl: Path, boss: Path, record: dict, waterline_z: float, label: str) -> HullManifest:
    info = record["files"][stl.name]
    return HullManifest.from_dict({
        "source_file": f"JBC_IGES.zip (jbc.igs, jbc-spacer.igs, jbc-boss.igs, jbc-boss-cap.igs) -> {stl.name}",
        "source_sha256": info["sha256"],
        "units_in": "mm",
        "scale_to_m": 0.001,
        "orientation": {"x": "forward", "y": "port", "z": "up"},
        "origin": "aft_perpendicular_keel",
        "lpp_m": jr.HULL["lpp_m"],
        "beam_m": jr.HULL["beam_m"],
        # The builder places the free surface (or the double-body symmetry
        # plane) at z = draft_m. For the fixed-attitude runs that is the
        # waterline in the moved-hull frame, not the static draft.
        "draft_m": waterline_z,
        "wetted_surface_m2": jr.HULL["wetted_surface_m2"],
        "displacement_m3": jr.HULL["displacement_m3"],
        "watertight": record["hull"]["watertight"],
        "n_triangles": info["triangles"],
        "bbox_min_m": info["bbox_min_m"],
        "bbox_max_m": info["bbox_max_m"],
        "regions": {
            "label": label,
            "regions": [
                {"name": "hull", "role": "hull", "stl": stl.name, "watertight": record["hull"]["watertight"]},
                {"name": "boss", "role": "appendage", "stl": boss.name, "watertight": record["boss"]["watertight"]},
            ],
            "union": {"wetted_surface_external_m2": jr.HULL["wetted_surface_m2"],
                      "source": "published S0 = 0.2494 Lpp^2 (Tokyo 2015 case 1.1a)"},
        },
    })


def main(argv=None) -> int:
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--stl-dir", type=Path, required=True)
    ap.add_argument("--out", type=Path, required=True)
    ap.add_argument("--ranks", type=int, default=4)
    ap.add_argument("--end-time", type=int, default=20000)
    ap.add_argument("--only", nargs="*", default=None)
    a = ap.parse_args(argv)
    record = json.loads((a.stl_dir / "hull_stl_repair.json").read_text())
    a.out.mkdir(parents=True, exist_ok=True)
    common = dict(velocity=jr.CONDITION["velocity_m_s"], reynolds=jr.CONDITION["reynolds"],
                  density=jr.CONDITION["density_kg_m3"], ranks=a.ranks)
    built = {}
    dyn_hull, dyn_boss = a.stl_dir / "jbc_hull_dynamic.stl", a.stl_dir / "jbc_boss_dynamic.stl"
    m_dyn = manifest(dyn_hull, dyn_boss, record, record["attitude"]["waterline_z_m"], "case 1.1a attitude")
    boss_dyn = SurfaceRegion(name="boss", stl_path=dyn_boss, refinement_level=BOSS_LEVEL)
    for grid, base in GRIDS.items():
        name = f"vof_{grid}"
        if a.only and name not in a.only:
            continue
        cfg = HullCaseConfig(manifest=m_dyn, stl_path=dyn_hull, name=name, appendages=(boss_dyn,),
                             base_cell_size=base, free_surface_cells_per_wavelength=None,
                             end_time=a.end_time, write_interval=a.end_time // 4, **common)
        built[name] = str(build_hull_case(cfg, a.out))
    if not a.only or "double_body" in a.only:
        st_hull, st_boss = a.stl_dir / "jbc_hull_static.stl", a.stl_dir / "jbc_boss_static.stl"
        m_st = manifest(st_hull, st_boss, record, jr.HULL["draft_m"], "static even keel")
        cfg = DoubleBodyCaseConfig(manifest=m_st, stl_path=st_hull, name="double_body",
                                   appendages=(SurfaceRegion(name="boss", stl_path=st_boss,
                                                             refinement_level=BOSS_LEVEL),),
                                   base_cell_size=MEDIUM_BASE_M, **common)
        built["double_body"] = str(build_double_body_case(cfg, a.out))
    (a.out / "grids.json").write_text(json.dumps(GRIDS, indent=1) + "\n")
    print(json.dumps({"grids_base_cell_m": GRIDS, "cases": built}, indent=1))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
