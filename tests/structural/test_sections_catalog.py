# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Production catalogue bridge to the sections dispatcher (#1695).

Synthetic catalogue rows only; the designations are lookup labels. Row W14x90:
d 10 in, bf 6 in, tf 1 in, tw 0.5 in, k_des 1.25 in, so the fillet radius by the
existing convention r = k_des - tf is 0.25 in. With the exact 25.4 mm per inch
(NIST SP 811, Appendix B.8) the dispatcher receives d 254, b 152.4, t_f 25.4,
t_w 12.7 and r 6.35 mm. The other rows differ in depth so a wrong row is visible.
The dispatcher is replaced by a spy; no mesh or solve runs here.
"""

from __future__ import annotations

import copy
import json
import math

import pytest
import yaml

from digitalmodel import section_catalog, sections

ROW = {"d": 10.0, "bf": 6.0, "tf": 1.0, "tw": 0.5, "k_des": 1.25, "A": 16.0}
EXPECTED_MM = {"d": 254.0, "b": 152.4, "t_f": 25.4, "t_w": 12.7, "r": 6.35}


def _catalog(tmp_path, rows=None, name="shapes.yaml"):
    rows = rows if rows is not None else {
        "W14x90": dict(ROW), "W12x50": dict(ROW, d=12.0), "W14x30": dict(ROW, d=11.0)}
    path = tmp_path / name
    path.write_text(yaml.safe_dump({"shapes": rows}, sort_keys=False), encoding="utf-8")
    return path


@pytest.fixture
def spy(monkeypatch):
    calls = []
    result = sections.SectionProperties("W14x90", "i_section", 1, 2, 3, 4, 5, 6, 7)

    def dispatcher(section_type, dimensions):
        calls.append((section_type, dict(dimensions)))
        return result

    monkeypatch.setattr(sections, "compute_section_properties", dispatcher)
    return calls, result


@pytest.mark.parametrize("name", ["W14x90", "w14X90", "W14X90"])
def test_converted_dimensions_reach_the_dispatcher(tmp_path, spy, name):
    calls, result = spy
    actual = section_catalog.compute_catalog_section(name, catalog_path=_catalog(tmp_path))
    assert actual is result
    assert len(calls) == 1
    section_type, dims = calls[0]
    assert section_type == "i_section"
    assert dims.pop("label") == "W14x90"
    assert dims.pop("mesh_size") == 10
    assert dims == pytest.approx(EXPECTED_MM, rel=1e-15)


def test_mesh_size_is_an_area_and_is_not_scaled(tmp_path, spy):
    calls, _ = spy
    section_catalog.compute_catalog_section(
        "W12x50", catalog_path=_catalog(tmp_path), mesh_size=2.5)
    assert calls[0][1]["mesh_size"] == 2.5
    assert calls[0][1]["d"] == pytest.approx(12.0 * 25.4)  # row selection


def test_result_round_trips_through_json(tmp_path, spy):
    actual = section_catalog.compute_catalog_section("W14x90", catalog_path=_catalog(tmp_path))
    assert json.loads(json.dumps(actual.to_dict())) == actual.to_dict()


def test_changed_file_is_read_again_without_a_stale_cache(tmp_path, spy):
    calls, _ = spy
    path = _catalog(tmp_path)
    section_catalog.compute_catalog_section("W14x90", catalog_path=path)
    _catalog(tmp_path, {"W14x90": dict(ROW, d=20.0)})
    section_catalog.compute_catalog_section("W14x90", catalog_path=path)
    assert [c[1]["d"] for c in calls] == pytest.approx([254.0, 508.0])


def test_catalog_file_and_rows_are_not_mutated(tmp_path, spy):
    path = _catalog(tmp_path)
    before = path.read_bytes()
    rows = section_catalog.load_catalog_rows(path)
    original = copy.deepcopy(rows)
    section_catalog.compute_catalog_section("W14x90", catalog_path=path)
    assert path.read_bytes() == before
    assert section_catalog.load_catalog_rows(path) == original


def test_unknown_designation_names_the_choices(tmp_path, spy):
    with pytest.raises(KeyError, match="Shape 'W99x99' not found") as error:
        section_catalog.compute_catalog_section("W99x99", catalog_path=_catalog(tmp_path))
    assert "Available: W12x50, W14x30, W14x90" in str(error.value)
    assert spy[0] == []


@pytest.mark.parametrize("text", ["[]\n", "shapes: []\n", "other: {}\n", "shapes:\n  W14x90: 3\n"])
def test_invalid_catalog_shape_fails_before_analysis(tmp_path, spy, text):
    path = tmp_path / "bad.yaml"
    path.write_text(text, encoding="utf-8")
    with pytest.raises((ValueError, KeyError)):
        section_catalog.compute_catalog_section("W14x90", catalog_path=path)
    assert spy[0] == []


@pytest.mark.parametrize("field", ["d", "bf", "tf", "tw", "k_des"])
@pytest.mark.parametrize("value", [None, "10", True, math.nan, math.inf, 0.0, -1.0])
def test_invalid_dimension_fails_before_analysis(tmp_path, spy, field, value):
    row = dict(ROW)
    if value is None:
        del row[field]
    else:
        row[field] = value
    with pytest.raises(ValueError, match=field):
        section_catalog.compute_catalog_section(
            "W14x90", catalog_path=_catalog(tmp_path, {"W14x90": row}))
    assert spy[0] == []


@pytest.mark.parametrize("changes,match", [
    ({"d": 2.0}, "d > 2"), ({"bf": 0.5}, "bf > tw"), ({"k_des": 0.5}, "k_des >= tf")])
def test_invalid_geometry_fails_before_analysis(tmp_path, spy, changes, match):
    with pytest.raises(ValueError, match=match):
        section_catalog.compute_catalog_section(
            "W14x90", catalog_path=_catalog(tmp_path, {"W14x90": dict(ROW, **changes)}))
    assert spy[0] == []


@pytest.mark.parametrize("mesh", [0, -1.0, math.nan, math.inf, True, "10"])
def test_invalid_mesh_size_fails_before_analysis(tmp_path, spy, mesh):
    with pytest.raises(ValueError, match="mesh_size"):
        section_catalog.compute_catalog_section(
            "W14x90", catalog_path=_catalog(tmp_path), mesh_size=mesh)
    assert spy[0] == []


def test_catalog_path_is_required():
    with pytest.raises(TypeError):
        section_catalog.compute_catalog_section("W14x90")  # no implicit dataset path


def test_normalization_matches_the_script_convention():
    assert section_catalog.normalize_designation("w14X90") == "W14x90"
