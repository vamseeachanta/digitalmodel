"""SCR axial drag coefficients in the catalogue and the modular writer (#7289).

Comparator: each A05 line type gives its axial drag coefficient ``Cdz`` in
``05_line_types.yml`` (dimensionless, so no unit conversion). The catalogue
records the Cdz of each line type the row's line uses, in the order of first
use along the line, as ``axial_drag.line_type_cdz``. The modular writer
gives every line type its source Cdz, not the generator default (0.008 in
``modular_generator/schema/riser.py``).
"""

from __future__ import annotations

import copy
import json
import shutil
from datetime import datetime, timedelta
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.data_systems import engineering_databases as catalogues
from digitalmodel.data_systems.scr_cases import modular_case
from digitalmodel.parametrics.case_spec_orcaflex import to_modular_spec

ROOT = Path(__file__).resolve().parents[2]
DIRECTORY = ROOT / "data/scr_configurations"
A05 = ROOT / "docs/domains/orcaflex/examples/modular/A05"
ROWS = {
    "a05-semisub-flexjoint": ("A05 Catenary with semisub", "Riser with Flexjoint"),
    "a05-semisub-tsj": ("A05 Catenary with semisub", "Riser with TSJ"),
    "a05-spar-flexjoint": ("A05 Catenary with spar", "Riser"),
}
LAYOUT = {
    "vessel_name": "Semi", "vessel_type_name": "Semi type", "vessel_position_m": [0.0, 0.0, 0.0],
    "end_a_position_m": [30.0, 0.0, -20.0], "end_a_azimuth_deg": 0.0,
    "end_b_position_m": [1700.0, 0.0, 0.0], "end_b_azimuth_deg": 0.0,
    "end_b_declination_deg": 90.0, "segment_length_m": 10.0, "added_mass_coefficient": 1.0,
    "wave_heading_deg": 180.0, "time_step_s": 0.1,
}


def _model(name, part):
    return yaml.safe_load((A05 / name / "includes" / part).read_text(encoding="utf-8"))


def _source_cdz(row_id):
    name, line_name = ROWS[row_id]
    (line,) = [x for x in _model(name, "07_lines.yml")["Lines"] if x["Name"] == line_name]
    used = list(dict.fromkeys(s[0] for s in line["LineType, Length, TargetSegmentLength"]))
    types = {t["Name"]: t["Cdz"] for t in _model(name, "05_line_types.yml")["LineTypes"]}
    return [{"line_type": t, "cdz": types[t]} for t in used]


def rows():
    return {row["id"]: row for row in catalogues.load_scr_configurations(DIRECTORY)}


@pytest.mark.parametrize("row_id", sorted(ROWS))
def test_axial_drag_equals_the_source_model(row_id):
    assert rows()[row_id]["axial_drag"]["line_type_cdz"] == _source_cdz(row_id)


def test_spot_values():
    # A05 semisub: Flexjoint, TSJ, Riser Pipe and Flowline Cdz 0; Straked Cdz 0.25.
    cdz = {i["line_type"]: i["cdz"] for i in rows()["a05-semisub-tsj"]["axial_drag"]["line_type_cdz"]}
    assert cdz == {"TSJ": 0, "Straked": 0.25, "Riser Pipe": 0, "Flowline": 0}


@pytest.mark.parametrize("row_id", ["a05-semisub-flexjoint", "a05-spar-flexjoint"])
def test_modular_writer_carries_the_source_cdz(row_id):
    out = modular_case(row_id, layout=LAYOUT)
    got = {lt["name"]: lt["axial_drag_coefficient"] for lt in out["line_types"]}
    assert got == {"flex_joint": 0.0, "straked": 0.25, "riser_pipe": 0.0, "flowline": 0.0}
    spec = to_modular_spec(out)
    assert [lt.axial_drag_coefficient for lt in spec.riser.line_types] == [0.0, 0.25, 0.0, 0.0]


def _bad_catalogue(tmp_path, change):
    target = tmp_path / "scr_configurations"
    shutil.copytree(DIRECTORY, target)
    path = target / "data.json"
    data = json.loads(path.read_text(encoding="utf-8"))
    change(data["records"][0]["axial_drag"]["line_type_cdz"])
    path.write_text(json.dumps(data), encoding="utf-8")
    return target


@pytest.mark.parametrize("change, match", [
    (lambda items: items.pop(), "line types"),
    (lambda items: items.reverse(), "line types"),
    (lambda items: items[1].update(cdz=0.3), "straked"),
])
def test_loader_refuses_inconsistent_axial_drag(tmp_path, change, match):
    with pytest.raises(catalogues.CatalogueValidationError, match=match):
        catalogues.load_scr_configurations(_bad_catalogue(tmp_path, change))


def test_loader_refuses_negative_cdz(tmp_path):
    def negative(items):
        items[0]["cdz"] = -0.1

    with pytest.raises(catalogues.CatalogueValidationError):
        catalogues.load_scr_configurations(_bad_catalogue(tmp_path, negative))


@pytest.mark.parametrize("edit", ["duplicate", "missing"])
def test_axial_drag_requires_each_source_type_once(tmp_path, edit):
    target = tmp_path / "scr_configurations"
    shutil.copytree(DIRECTORY, target)
    path = target / "data.json"
    data = json.loads(path.read_text(encoding="utf-8"))
    row = data["records"][0]
    axial = row["axial_drag"]["line_type_cdz"]
    normal = row["normal_drag"]["line_type_cdn"]
    if edit == "duplicate":
        axial.append({"line_type": "Riser Pipe", "cdz": 0.008})
        normal.append(copy.copy(normal[2]))
    else:
        assert axial.pop(1)["line_type"] == normal.pop(1)["line_type"] == "Straked"
    path.write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(catalogues.CatalogueValidationError, match="line type"):
        catalogues.load_scr_configurations(target)


@pytest.mark.parametrize("tables", ["both", "no-normal", "normal-only"])
@pytest.mark.parametrize("edit", [
    pytest.param(lambda items: items.pop(1), id="missing-straked"),
    pytest.param(lambda items: items.pop(), id="missing-flowline"),
    pytest.param(lambda items: items.reverse(), id="reversed"),
])
def test_loader_checks_drag_against_source_sections(tmp_path, tables, edit):
    directory = tmp_path / "scr"
    shutil.copytree(DIRECTORY, directory)
    path = directory / "data.json"
    data = json.loads(path.read_text(encoding="utf-8"))
    row = data["records"][0]
    if tables != "normal-only":
        edit(row["axial_drag"]["line_type_cdz"])
    if tables == "no-normal":
        del row["normal_drag"]
    else:
        edit(row["normal_drag"]["line_type_cdn"])
    path.write_text(json.dumps(data), encoding="utf-8")

    table = "normal drag" if tables == "normal-only" else "axial drag"
    with pytest.raises(catalogues.CatalogueValidationError, match=f"{table}.*source_sections"):
        catalogues.load_scr_configurations(directory)


@pytest.mark.parametrize("field", ["axial_drag", "straked_section"])
def test_cdz_scalar_domain(field):
    # Exercise scalars that cannot be represented in a JSON file.
    row = json.loads((DIRECTORY / "data.json").read_text(encoding="utf-8"))["records"][0]
    drag = row["axial_drag"]
    entry = drag["line_type_cdz"][1]
    entry["cdz"] = np.int64(0)
    row["straked_section"]["cdz"] = np.uint32(0)
    catalogues._check_axial_drag(drag, row)

    target = entry if field == "axial_drag" else row["straked_section"]
    for bad in (False, np.bool_(False), np.ma.masked, np.nan, np.inf, None, -1,
                timedelta(0), datetime(2000, 1, 1), np.timedelta64(0, "s"),
                np.datetime64("2000-01-01"), 0j, "0", "bad"):
        target["cdz"] = bad
        with pytest.raises(catalogues.CatalogueValidationError, match=field):
            catalogues._check_axial_drag(drag, row)


def test_loader_refuses_missing_cdz_column(tmp_path):
    def drop_column(items):
        for item in items:
            del item["cdz"]

    with pytest.raises(catalogues.CatalogueValidationError, match="line_type_cdz.*required"):
        catalogues.load_scr_configurations(_bad_catalogue(tmp_path, drop_column))
