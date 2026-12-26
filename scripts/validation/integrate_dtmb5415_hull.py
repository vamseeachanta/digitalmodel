"""Integrate the SIMMAN 2008 DTMB 5415 hull IGES into Holtrop-Mennen inputs.

Issue 7715. The IGES is not committed (its header names a copyright holder,
left blank). Download the zip named in
``tests/fixtures/test_vectors/marine/dtmb5415_hull_integration.yaml``, check
its SHA-256, unzip it, and run:

    python scripts/validation/integrate_dtmb5415_hull.py path/to/5415.igs \
        --out tests/fixtures/test_vectors/marine/dtmb5415_hull_integration.yaml

Without ``--out`` the results are printed. The run repeats every integral at
three grids and at three seam positions in the overlap of patches 1 and 2
(x 0.654 to 0.824 m), so the spread is part of the record.
"""

from __future__ import annotations

import argparse
import hashlib
import importlib.util
import sys
from pathlib import Path

import yaml

_HERE = Path(__file__).resolve()
_MODULE = _HERE.parents[2] / "src" / "digitalmodel" / "naval_architecture" / "hull_iges_hydrostatics.py"


def _load_module():
    spec = importlib.util.spec_from_file_location("hull_iges_hydrostatics", _MODULE)
    mod = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = mod
    spec.loader.exec_module(mod)
    return mod


GRIDS = (120, 240, 480)
#: Patch 1 ends at x = 0.8238456 and patch 2 starts at x = 0.654242
#: (their u0 edges); between them the two patches cover the same hull.
SEAMS = (0.654242, 0.739, 0.8238456)
SEAM_REFERENCE = 0.739
#: INSEAN model (scale 24.830): stated draft, Lpp, Lwl and Bwl.
DRAFT_M = 0.248
LPP_M = 5.719
LWL_M = 5.726
BWL_M = 0.768
SCALE = 24.830


def run(iges: Path) -> dict:
    h = _load_module()
    patches = h.read_iges_bspline_surfaces(iges)
    if len(patches) != 3:
        raise ValueError(f"expected 3 surfaces, found {len(patches)}")
    rows = []
    for grid in GRIDS:
        for seam in SEAMS:
            tri = {
                "bow": h.clip_half_space(h.oriented_patch_triangles(patches[0], grid, (0, 1, 0)), 0, seam, "below"),
                "side": h.clip_half_space(h.oriented_patch_triangles(patches[1], grid, (0, 1, 0)), 0, seam, "above"),
                "transom": h.oriented_patch_triangles(patches[2], grid, (1, 0, 0)),
            }
            wl = h.waterline_extent(tri, DRAFT_M)
            hs = h.hydrostatics(tri, DRAFT_M, [])
            stem = h.transverse_section(tri, wl["x_fwd"], DRAFT_M)
            fp = h.transverse_section(tri, 0.0, DRAFT_M)
            aft10 = h.transverse_section(tri, 0.010, DRAFT_M)
            mid = h.transverse_section(tri, LPP_M / 2.0, DRAFT_M)
            rows.append({
                "grid": grid, "seam_x_m": seam,
                "volume_m3": hs["volume"],
                "waterplane_area_m2": hs["waterplane_area"],
                "wetted_surface_m2": hs["wetted_surface"],
                "transom_area_m2": hs["transom_area"],
                "lcb_x_m": hs["lcb_x"],
                "waterline_x_fwd_m": wl["x_fwd"], "waterline_x_aft_m": wl["x_aft"],
                "waterline_half_breadth_max_m": wl["half_breadth_max"],
                "section_at_stem_m2": stem["area"],
                "section_at_x0_m2": fp["area"],
                "section_at_x0_zc_m": fp["zc"],
                "section_at_x0010_m2": aft10["area"],
                "section_at_x0010_zc_m": aft10["zc"],
                "midship_section_m2": mid["area"],
            })
    return {"rows": rows}


def _spread(rows, key):
    vals = [r[key] for r in rows]
    return min(vals), max(vals)


def summary(iges: Path, result: dict) -> dict:
    rows = [{k: (float(v) if not isinstance(v, int) else v) for k, v in r.items()} for r in result["rows"]]
    ref = next(r for r in rows if r["grid"] == GRIDS[-1] and r["seam_x_m"] == SEAM_REFERENCE)
    lwl = ref["waterline_x_aft_m"] - ref["waterline_x_fwd_m"]

    def item(key, value, unit, scale_power):
        lo, hi = _spread(rows, key)
        return {
            "value": round(value, 6), "unit": unit,
            "full_scale": round(value * SCALE ** scale_power, 4) if scale_power else round(value, 6),
            "spread_min": round(lo, 6), "spread_max": round(hi, 6),
        }

    return {
        "iges_sha256": hashlib.sha256(Path(iges).read_bytes()).hexdigest(),
        "reference_run": {"grid": GRIDS[-1], "seam_x_m": SEAM_REFERENCE, "draft_m": DRAFT_M},
        "results": {
            "volume_m3": item("volume_m3", ref["volume_m3"], "m3", 3),
            "waterplane_area_m2": item("waterplane_area_m2", ref["waterplane_area_m2"], "m2", 2),
            "cwp_on_stated_lwl_bwl": {"value": round(ref["waterplane_area_m2"] / (LWL_M * BWL_M), 4)},
            "wetted_surface_m2": item("wetted_surface_m2", ref["wetted_surface_m2"], "m2", 2),
            "at_m2": item("transom_area_m2", ref["transom_area_m2"], "m2", 2),
            "abt_m2_at_stem": item("section_at_stem_m2", ref["section_at_stem_m2"], "m2", 2),
            "section_at_x0_m2": item("section_at_x0_m2", ref["section_at_x0_m2"], "m2", 2),
            "section_at_x0010_m2": item("section_at_x0010_m2", ref["section_at_x0010_m2"], "m2", 2),
            "section_at_x0010_zc_m": item("section_at_x0010_zc_m", ref["section_at_x0010_zc_m"], "m", 1),
            "midship_section_m2": item("midship_section_m2", ref["midship_section_m2"], "m2", 2),
            "cb_on_stated_lpp": {"value": round(ref["volume_m3"] / (LPP_M * BWL_M * DRAFT_M), 4)},
            "cm_on_stated_bwl": {"value": round(ref["midship_section_m2"] / (BWL_M * DRAFT_M), 4)},
            "wetted_surface_full_scale_m2": {"value": round(ref["wetted_surface_m2"] * SCALE ** 2, 1)},
            "lwl_m": {"value": round(lwl, 5)},
            "bwl_m": {"value": round(2 * ref["waterline_half_breadth_max_m"], 5)},
            "lcb_x_m": item("lcb_x_m", ref["lcb_x_m"], "m", 1),
            "waterline_x_fwd_m": {"value": round(ref["waterline_x_fwd_m"], 6)},
        },
        "runs": [{k: (round(v, 7) if isinstance(v, float) else v) for k, v in r.items()} for r in rows],
    }


def main(argv=None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("iges", type=Path)
    ap.add_argument("--out", type=Path)
    args = ap.parse_args(argv)
    s = summary(args.iges, run(args.iges))
    if args.out:
        args.out.write_text(
            args.out.read_text(encoding="utf-8").split("\nintegration:")[0].rstrip("\n") + "\n\n"
            + yaml.safe_dump({"integration": s}, sort_keys=False, width=100),
            encoding="utf-8",
        )
    else:
        print(yaml.safe_dump(s, sort_keys=False, width=100))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
