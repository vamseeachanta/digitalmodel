"""The fleet brute-force folder runs the riser frame over all ten types."""
import csv
import importlib
import sys
from pathlib import Path

import pytest

from digitalmodel.riser_frame import runner
from digitalmodel.riser_frame.result_table import FIELDS

FOLDER = Path(__file__).resolve().parents[2] / "scripts/riser_capability/fleet_brute_force"


@pytest.fixture(scope="module")
def fleet():
    sys.path.insert(0, str(FOLDER.parent))
    try:
        yield {n: importlib.import_module(f"fleet_brute_force.{n}") for n in ("frame", "matrix")}
    finally:
        sys.path.remove(str(FOLDER.parent))


def test_every_fleet_label_maps_to_a_frame_type(fleet):
    labels = {c["riser_type"] for c in fleet["matrix"].build_cases()} - {"all"}
    assert labels == set(fleet["frame"].FLEET_TO_FRAME)
    assert set(fleet["frame"].FLEET_TO_FRAME.values()) <= set(runner.TYPE_IDS)
    cover = fleet["frame"].coverage()
    assert sorted(cover["expanded"] + cover["frame_only"]) == sorted(runner.TYPE_IDS)


def test_frame_rows_write_one_flat_table(fleet, tmp_path):
    table = [row.flat() for row in runner.run(["ttr", "jumper"], ["operating"])]
    fleet["frame"].write(table, tmp_path)
    with (tmp_path / "rows.csv").open(encoding="utf-8") as stream:
        read = list(csv.DictReader(stream))
    assert len(read) == len(table)
    assert all(f in read[0] and f"{f}_reason" in read[0] for f in FIELDS)
    # a gap is an empty cell with a reason, never a zero
    for row in read:
        for f in FIELDS:
            assert (row[f] == "") == (row[f"{f}_reason"] != "")
