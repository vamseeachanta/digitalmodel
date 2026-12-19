"""Expand the public fleet tables and study.yml into the riser case matrix.

``--refresh`` rewrites rigs.csv and hosts.csv from a worldenergydata checkout;
every other command reads the committed copies. The copies hold no rig, project or
operator name: ``source_row`` is the data row (first row after the header is 1) of the
public table at the commit recorded in study.yml. Water depths in the source rig
table are feet and are converted with the exact foot.
"""

import argparse
import csv
from functools import lru_cache
from pathlib import Path

import yaml

ROOT = Path(__file__).resolve().parents[3]
DATA = ROOT / "data/riser_fleet_study"
FOOT_M = 0.3048  # exact, NIST SP 811 (2008) Appendix B.9
FLOATERS = ("drillship", "semi_submersible")
RIG_FIELDS = {
    "RIG_TYPE": "host_type", "WATER_DEPTH_RATING_FT": "rating_ft",
    "MAX_WATER_DEPTH_FT": "deepest_bsee_well_ft", "LOA_M": "loa_m", "BEAM_M": "beam_m",
    "DRAFT_M": "draft_m", "DISPLACEMENT_TONNES": "displacement_t", "MOONPOOL_LENGTH_M": "moonpool_length_m",
    "MOONPOOL_WIDTH_M": "moonpool_width_m", "DIMENSION_CONFIDENCE": "dimension_confidence",
    "DATA_SOURCE": "data_source",
}
HOST_TYPES = ("fpso", "semi", "spar", "tlp")


@lru_cache(maxsize=1)
def study():
    return yaml.safe_load((DATA / "study.yml").read_text(encoding="utf-8"))


def number(text):
    return float(text) if text not in ("", None) else None


def _write(path, rows):
    with path.open("w", newline="", encoding="utf-8") as stream:
        writer = csv.DictWriter(stream, fieldnames=list(rows[0]), lineterminator="\n")
        writer.writeheader()
        writer.writerows(rows)


def refresh(checkout):
    """Copy the consumed columns of the public tables (floaters and floating hosts only)."""
    sources = study()["source_tables"]
    with (checkout / sources["rigs"]).open(encoding="utf-8") as stream:
        rigs = [(row["RIG_NAME"], {"source_row": n, **{new: row[old] for old, new in RIG_FIELDS.items()}})
                for n, row in enumerate(csv.DictReader(stream), 1) if row["RIG_TYPE"] in FLOATERS]
    rigs.sort(key=lambda r: (r[1]["host_type"], r[0]))
    _write(DATA / "rigs.csv", [{"host_id": f"R{i:03d}", **r} for i, (_, r) in enumerate(rigs, 1)])
    with (checkout / sources["hosts"]).open(encoding="utf-8") as stream:
        hosts = [(r["PROJECT"], {"source_row": n, "host_type": r["DEVELOPMENT_TYPE"].removeprefix("new_host_"),
                                 "country": r["COUNTRY"], "water_depth_m": r["WATER_DEPTH_M"]})
                 for n, r in enumerate(csv.DictReader(stream), 1)
                 if r["DEVELOPMENT_TYPE"].removeprefix("new_host_") in HOST_TYPES]
    hosts.sort(key=lambda r: (r[1]["host_type"], r[0]))
    _write(DATA / "hosts.csv", [{"host_id": f"H{i:03d}", **h} for i, (_, h) in enumerate(hosts, 1)])


def _read(name):
    with (DATA / name).open(encoding="utf-8") as stream:
        return list(csv.DictReader(stream))


def rig_depths(rating_m):
    """Standard depths within the rating, then the rating itself."""
    depths = [float(d) for d in study()["standard_depths_m"] if d <= rating_m]
    return depths if rating_m in depths else [*depths, rating_m]


def build_cases():
    """Return every case as a flat dictionary, in a deterministic order."""
    doc = study()
    drilling, production, workover = doc["drilling"], doc["production"], doc["completion_workover"]
    cases = []

    def add(case_id, family, host, **fields):
        cases.append({"case_id": case_id, "family": family, "host_id": host["host_id"],
                      "host_type": host["host_type"], **fields})

    for rig in _read("rigs.csv"):
        base = {"depth_basis": "rig rating", "particulars": {k: number(rig[k]) for k in (
            "loa_m", "beam_m", "draft_m", "displacement_t", "moonpool_length_m", "moonpool_width_m")}}
        rating = number(rig["rating_ft"])
        if rating is None:
            add(f"{rig['host_id']}-MDR-no-rating", "drilling", rig, riser_type="MDR", water_depth_m=None, **base)
            continue
        rating_m = round(rating * FOOT_M, 1)
        for depth in rig_depths(rating_m):
            fields = {**base, "depth_basis": "rig rating" if depth == rating_m else "standard depth"}
            for sea in doc["metocean"]:
                for mud in drilling["mud_density_kg_m3"]["value"]:
                    for foam in drilling["buoyancy_fraction"]["value"]:
                        for current in drilling["current_model"]["value"]:
                            add(f"{rig['host_id']}-MDR-{depth:g}m-{sea}-mud{mud:g}-foam{foam:g}-{current}", "drilling",
                                rig, riser_type="MDR", water_depth_m=depth, metocean=sea, mud_density_kg_m3=mud,
                                buoyancy_fraction=foam, current_model=current, **fields)
        for depth in workover["depths_m"]:
            if depth <= rating_m:
                for ratio in workover["top_tension_ratio"]["value"]:
                    add(f"{rig['host_id']}-CWO-{depth}m-t{ratio:g}", "workover", rig, riser_type="CWO",
                        water_depth_m=float(depth), top_tension_ratio=ratio, depth_basis="standard depth")

    hosts = [(h, number(h["water_depth_m"]), "host site") for h in _read("hosts.csv")]
    hosts += [({"host_id": f"G-{t}", "host_type": t}, float(d), "standard depth")
              for t in HOST_TYPES for d in doc["standard_depths_m"]]
    for host, depth, basis in hosts:
        if depth is None:
            add(f"{host['host_id']}-no-depth", "production", host, riser_type="all", water_depth_m=None,
                depth_basis=basis)
            continue
        lines = [(kind, pipe) for kind in ("SCR", "SLWR") for pipe in production["pipes"]]
        lines += [("FLEX-free-hanging", "flex-10in"), ("FLEX-lazy-wave", "flex-10in")]
        for kind, pipe in lines:
            for sea in doc["metocean"]:
                for contents in production["contents_kg_m3"]:
                    add(f"{host['host_id']}-{kind}-{pipe}-{depth:g}m-{sea}-{contents}", "production", host,
                        riser_type=kind, pipe=pipe, water_depth_m=depth, metocean=sea, contents=contents,
                        depth_basis=basis)
    return cases


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--refresh", type=Path, help="worldenergydata checkout")
    args = parser.parse_args()
    if args.refresh:
        refresh(args.refresh)
    print(len(build_cases()), "cases")
