"""Orcina A05 (OrcaFlex 11.5e), 07_lines.yml, from End A to End B.

The model files use ft (01_general.yml), assumed international. The conversion is
exact at 0.3048 m/ft (NIST SP 811, 2008 edition, Appendix B.8, foot).
"""

import json
import shutil

import pytest
import yaml

from digitalmodel.data_systems.engineering_databases import (
    CatalogueValidationError,
    load_scr_configurations,
)
from digitalmodel.data_systems.scr_cases import modular_case
from digitalmodel.parametrics.case_spec_orcaflex import to_modular_spec
from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator

from .test_scr_configurations_7289 import DIRECTORY, SOURCES, _model, rows
from .test_scr_modular_case_7289 import _layout_from_example

TABLE = "LineType, Length, TargetSegmentLength"
SEMI = "a05-semisub-flexjoint"
SPAR = "a05-spar-flexjoint"
TSJ = "a05-semisub-tsj"


def _published(row_id):
    model, name = SOURCES[row_id]
    assert _model(model, "01_general.yml")["General"]["LengthUnits"] == "ft"
    lines = _model(model, "07_lines.yml")["Lines"]
    (line,) = [line for line in lines if line["Name"] == name]
    return line[TABLE]


def _source_layout():
    layout = _layout_from_example()
    del layout["segment_length_m"]
    return layout


@pytest.mark.parametrize("row_id", [SEMI, TSJ, SPAR])
def test_every_catalogued_section_matches_a05(row_id):
    row = rows()[row_id]
    assert TABLE in row["citation"]["table"]
    for item, (name, length, target) in zip(row["source_sections"], _published(row_id), strict=True):
        assert item["line_type"] == name
        assert item["length_m"] == pytest.approx(length * 0.3048, rel=1e-12)
        assert item["target_segment_length_m"] == pytest.approx(target * 0.3048, rel=1e-12)


@pytest.mark.parametrize("row_id,count,total,index,length", [
    # Semisub: (9 + 4001 + 5200 + 1400) ft. Section 13 is 820 ft at 2 ft.
    (SEMI, 19, 3233.928, 12, 249.936),
    # Spar: (9 + 4001 + 3790 + 2010) ft. Section 25 is 800 ft at 2 ft.
    (SPAR, 33, 2990.088, 24, 243.840),
])
def test_generated_yamls_preserve_boundaries_and_targets(tmp_path, row_id, count, total, index, length):
    case = modular_case(row_id, layout=_source_layout(), use_source_segments=True)
    assert case["basis"]["status"] == "synthetic"
    assert "07_lines.yml" in case["basis"]["statement"]
    assert not any("segment" in gap for gap in case["not_established"])
    assert any("not run" in gap for gap in case["not_established"])
    coarse = modular_case(row_id, layout=_layout_from_example())
    assert coarse["case_id"] != case["case_id"]
    assert len(coarse["structure"]["lines"][0]["sections"]) == 4
    assert any("segment" in gap for gap in coarse["not_established"])
    ModularModelGenerator.from_spec(to_modular_spec(case)).generate(tmp_path)
    path = tmp_path / "includes" / "07_riser_lines.yml"
    (line,) = yaml.safe_load(path.read_text(encoding="utf-8"))["Lines"]
    actual = line[TABLE]
    assert len(actual) == count
    assert sum(s[1] for s in actual) == pytest.approx(total, abs=1e-9)
    assert actual[index] == ["riser_pipe", length, 0.6096]
    names = {"Flexjoint": "flex_joint", "Straked": "straked",
             "Riser Pipe": "riser_pipe", "Flowline": "flowline"}
    for (kind, metres, target_m), (source, feet, target_ft) in zip(actual, _published(row_id), strict=True):
        assert kind == names[source]
        assert metres == pytest.approx(feet * 0.3048, rel=1e-12)
        assert target_m == pytest.approx(target_ft * 0.3048, rel=1e-12)


def test_source_segments_cannot_supply_missing_taper_profile():
    with pytest.raises(ValueError, match="not established"):
        modular_case(TSJ, layout=_source_layout(), use_source_segments=True)


def test_conflicting_mesh_requests_are_refused():
    with pytest.raises(ValueError, match="segment_length_m"):
        modular_case(SEMI, layout=_layout_from_example(), use_source_segments=True)


@pytest.mark.parametrize("flag", [None, 0, 1, "False", float("nan")])
def test_mesh_selection_requires_a_boolean(flag):
    with pytest.raises(ValueError, match="use_source_segments"):
        modular_case(SEMI, layout=_source_layout(), use_source_segments=flag)


@pytest.mark.parametrize("key,value", [
    ("segment_length_m", 50.01), ("segment_length_m", True), ("segment_length_m", "15"),
    ("segment_length_m", None), ("segment_length_m", float("nan")),
    ("vessel_position_m", [0, False, 0]), ("end_a_position_m", [0, 0]),
    ("end_b_position_m", [0, float("inf"), 0]), ("end_a_azimuth_deg", -1),
    ("end_b_azimuth_deg", 360), ("end_b_declination_deg", 181),
    ("wave_heading_deg", "90"), ("added_mass_coefficient", -0.01), ("time_step_s", 1.01),
])
def test_invalid_layout_refused(key, value):
    source = key != "segment_length_m"
    layout = _source_layout() if source else _layout_from_example()
    layout[key] = value
    with pytest.raises(ValueError, match=key):
        modular_case(SEMI, layout=layout, use_source_segments=source)


def _reject(tmp_path, edit):
    directory = tmp_path / "scr"
    shutil.copytree(DIRECTORY, directory)
    path = directory / "data.json"
    data = json.loads(path.read_text(encoding="utf-8"))
    row = next(r for r in data["records"] if r["id"] == SEMI)
    edit(row["source_sections"])
    path.write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(CatalogueValidationError):
        load_scr_configurations(directory)


@pytest.mark.parametrize("key", ["length_m", "target_segment_length_m"])
@pytest.mark.parametrize("bad", [float("nan"), float("inf"), None, True, "2", 0, -1, 51])
def test_invalid_section_lengths_refused(tmp_path, key, bad):
    _reject(tmp_path, lambda sections: sections[4].update({key: bad}))


@pytest.mark.parametrize("edit", [
    lambda s: s.clear(),
    lambda s: s[0].update(target_segment_length_m=1),
    lambda s: s[1].update(target_segment_length_m=4),  # Longer than this 11 ft section.
    lambda s: s[3].update(line_type="Riser Pipe"),  # Interrupted straked run.
    lambda s: s.pop(10),  # Missing pipe length.
    lambda s: s[7].update(line_type="Straked"),  # Same total, wrong boundary.
    lambda s: s[-3].update(line_type="Flowline"),
])
def test_inconsistent_section_schedule_refused(tmp_path, edit):
    _reject(tmp_path, edit)
