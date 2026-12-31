"""Rebuild the assumed SLOR and BSR inputs from the public worked examples."""

import argparse
import json
import sys
from pathlib import Path

import yaml

if __name__ == "__main__" and not __package__:
    sys.path.insert(0, str(Path(__file__).resolve().parents[2]))

from scripts.riser_capability.build_free_standing_riser_worked_configurations import CASES, INPUTS, values
from scripts.riser_capability.build_bsr_worked_configurations import cases
from scripts.riser_capability.build_scr_slwr_worked_configurations import ROOT, write_or_check


def records():
    for name in CASES:
        if not name.startswith("hybrid-slor-"):
            continue
        doc = yaml.safe_load((ROOT / INPUTS / f"{name}.yml").read_text(encoding="utf-8"))
        study = values(doc, "study")
        yield {
            "id": name, "citation_id": "slor", "status": "assumed",
            "inputs": values(doc, "tower"), "limits": values(doc, "limits"),
            "flooded_compartments": [study["intact_flooded"], study["damaged_flooded"]],
        }
    for doc in cases():
        limits = {key: doc.pop(key) for key in (
            "min_ratio", "max_angle_deg", "allowable_scr_n", "min_radius_m"
        )}
        yield {
            "id": f"bsr-{doc['depth_m']}m", "citation_id": "bsr", "status": doc.pop("status"),
            "limits": limits, "uplift_factors": doc.pop("uplift_factors"),
            "inputs": {key: value for key, value in doc.items() if key != "source"},
        }


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--check", action="store_true")
    output = Path("data/slor_bsr_configurations/data.json")
    data = {"schema_version": 1, "database": output.parent.name, "records": list(records())}
    text = json.dumps(data, indent=2, allow_nan=False) + "\n"
    raise SystemExit(write_or_check({output: text}, check=parser.parse_args().check))
