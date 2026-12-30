"""Packaged vendor records and durable rigging summaries."""

import json
from importlib.resources import files
from pathlib import Path

import numpy as np
import openpyxl
import pytest

from digitalmodel.specialized.rigging import Rigging


def test_twinpath_workbook_g11():
    """Hanes Supply, Synthetic Slings, PDF page 13, TPXCF/TPXC 8500."""
    path = files("digitalmodel").joinpath("data/slings/MIS-ProductSheets_twinPathSlings.xlsx")
    with path.open("rb") as stream:
        sheet = openpyxl.load_workbook(stream, data_only=True)["Sheet1"]
    assert (sheet["A1"].value, sheet["G1"].value) == ("part_number", "w_lb_per_ft")
    assert (sheet["A11"].value, sheet["G11"].value) == (8500, 1.65)


def test_twinpath_8500_weight():
    # Hanes Supply, Synthetic Slings, p. 13.
    record, model = Rigging().get_sling({"subcategory": "twinpathslings", "part_number": 8500})
    assert record["w_lb_per_ft"] == model["weight_lb_per_ft"] == 1.65


@pytest.mark.parametrize("grade, part, tonnes, pounds", [
    ("G2130", 1019472, 2, 0.79),  # Crosby 2022, p. 26
    ("G2110", 2038740, 9.5, 11.4),  # Crosby 2022, p. 204
])
def test_shackle_mass_and_rating(grade, part, tonnes, pounds):
    record = Rigging().get_shackle({"subcategory": grade, "part_number": part})
    assert record["wll_te"] == tonnes
    assert "wll_lb" not in record
    assert record["w_lb"] == pounds


def test_summary_normalises_identifier_and_preserves_previous_json(tmp_path):
    rig = Rigging()
    rig.cfg = {"_config_dir_path": tmp_path}
    group = rig.get_rigging_group({"elements": [
        dict(category="shackle", subcategory="G2130", part_number=np.int64(1019472))
    ]})
    path = Path(rig._write_summary([group]))
    previous = path.read_bytes()
    assert json.loads(previous)["groups"][0]["elements"][0]["part_number"] == 1019472
    with pytest.raises(TypeError):
        rig._write_summary([{"label": object()}])
    assert path.read_bytes() == previous
