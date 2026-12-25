"""Lay out the onshore demo field on a real USGS 3DEP DEM tile (#1531).

Cross-repo path: worldenergydata ``fetch_dem`` (GeoTIFF, EPSG:4326) ->
``terrain.kind: dem_file`` -> ``screen_layout`` -> plot and scene files.

From the repository root, with worldenergydata installed (network needed):
    PYTHONPATH=src python examples/field_development/onshore_dem_layout.py
Offline, with a GeoTIFF or ESRI ASCII grid you already have:
    PYTHONPATH=src python examples/field_development/onshore_dem_layout.py --dem tile.tif

The tile is a small public 3DEP clip; it is written under the output folder
and must not be committed. The file's georeferencing is not read: the plan
extent in local metres is the haversine span of the bounding box
(``GeoPoint.distance_to``), a screening approximation, and the first stored
row is taken as the north edge. Demo assets sit within 0..3000 m, so the box
must span at least 3 km each way.
"""

import argparse
from pathlib import Path

import yaml

from digitalmodel.field_development import screen_layout
from digitalmodel.gis.core.geometry import GeoPoint

DEMO = Path("src/digitalmodel/field_development/data/onshore_demo_field.yml")
BBOX = (-102.10, 31.90, -102.06, 31.94)  # min_lon, min_lat, max_lon, max_lat


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--dem", type=Path, help="existing .tif/.asc covering BBOX")
    parser.add_argument("--out", type=Path, default=Path("outputs/field_development/dem"))
    args = parser.parse_args()
    args.out.mkdir(parents=True, exist_ok=True)
    dem = args.dem
    if dem is None:
        from worldenergydata.field_development.terrain import fetch_dem

        dem = fetch_dem(BBOX, args.out / "tile.tif", size=(64, 64))
    min_lon, min_lat, max_lon, max_lat = BBOX
    mid_lat = (min_lat + max_lat) / 2
    width = GeoPoint(min_lon, mid_lat).distance_to(GeoPoint(max_lon, mid_lat))
    height = GeoPoint(min_lon, min_lat).distance_to(GeoPoint(min_lon, max_lat))

    config = yaml.safe_load(DEMO.read_text(encoding="utf-8"))
    config["terrain"] = {"kind": "dem_file", "path": str(Path(dem).resolve()),
                         "x_min_m": 0.0, "x_max_m": width, "y_min_m": 0.0, "y_max_m": height}
    config_path = args.out / "onshore_dem_field.yml"
    config_path.write_text(yaml.safe_dump(config, sort_keys=False), encoding="utf-8")
    result = screen_layout(config_path, output_dir=args.out)
    print(f"terrain {width:.0f} m x {height:.0f} m from {Path(dem).name}")
    for flowline in result["flowlines"]:
        print(flowline["id"], f"{flowline['screening']['dp_total_kpa']:.1f} kPa")
    print("terrain source:", result["terrain"]["source"])
    print("plot:", result["plot_path"], "scene:", result["scene_path"])


if __name__ == "__main__":
    main()
