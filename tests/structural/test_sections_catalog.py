# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Catalogue bridge contracts with invented rows; no catalogue reference values.

Row SYN10x1: depth 10 in, flange 6 x 1 in, web 0.5 in, k 1.25 in. With the exact
25.4 mm inch: 254, 152.4, 25.4 and 12.7 mm, and a fillet of 0.25 in = 6.35 mm.
"""

from pathlib import Path

import pytest
import yaml

from digitalmodel import section_catalog, sections

ROW = {"d": 10.0, "bf": 6.0, "tf": 1.0, "tw": 0.5, "k_des": 1.25}
ROOT = Path(__file__).resolve().parents[2]


def write(path, shapes):
    path.write_text(yaml.safe_dump({"shapes": shapes}), encoding="utf-8")
    return path


@pytest.fixture
def catalog(tmp_path):
    return write(tmp_path / "shapes.yaml", {"SYN10x1": ROW, "SYN12x1": dict(ROW, d=12.0)})


@pytest.fixture
def calls(monkeypatch):
    """Replace the dispatcher, so no test here meshes unless it asks to."""
    seen = []
    result = sections.SectionProperties("SYN", "i_section", 1, 2, 3, 4, 5, 6, 7)

    def dispatch(section_type, dimensions):
        seen.append((section_type, dict(dimensions)))
        return result

    monkeypatch.setattr(section_catalog, "compute_section_properties", dispatch)
    seen_result = (seen, result)
    return seen_result


def test_row_is_converted_to_millimetres_and_dispatched_once(catalog, calls):
    seen, result = calls
    actual = section_catalog.compute_catalog_section(
        "syn10X1", catalog_path=catalog, mesh_size=40
    )
    assert actual is result
    (section_type, dimensions), = seen
    assert section_type == "i_section"
    assert dimensions.pop("label") == "SYN10x1"
    assert dimensions.pop("mesh_size") == 40.0  # mm^2 already: no inch factor
    assert dimensions == pytest.approx(
        {"d": 254.0, "b": 152.4, "t_f": 25.4, "t_w": 12.7, "r": 6.35}, rel=1e-12
    )


def test_designation_selects_its_own_row(catalog, calls):
    section_catalog.compute_catalog_section("SYN12x1", catalog_path=str(catalog))
    assert calls[0][0][1]["d"] == pytest.approx(304.8)


def test_changed_file_is_read_again(catalog, calls):
    section_catalog.compute_catalog_section("SYN10x1", catalog_path=catalog)
    write(catalog, {"SYN10x1": dict(ROW, d=20.0)})
    section_catalog.compute_catalog_section("SYN10x1", catalog_path=catalog)
    assert [call[1]["d"] for call in calls[0]] == pytest.approx([254.0, 508.0])


def test_unknown_designation_names_the_choices(catalog, calls):
    with pytest.raises(KeyError, match="Available: SYN10x1, SYN12x1"):
        section_catalog.compute_catalog_section("SYN99x9", catalog_path=catalog)
    assert calls[0] == []


@pytest.mark.parametrize("text", ["", "- 1", "shapes: [1]", "other: {}"])
def test_file_without_shapes_mapping_is_rejected(tmp_path, calls, text):
    path = tmp_path / "bad.yaml"
    path.write_text(text, encoding="utf-8")
    with pytest.raises(ValueError, match="'shapes' mapping"):
        section_catalog.compute_catalog_section("SYN10x1", catalog_path=path)
    assert calls[0] == []


@pytest.mark.parametrize("change", [
    {"d": 0.0}, {"bf": -6.0}, {"tf": True}, {"tw": "0.5"}, {"k_des": float("nan")},
    {"d": float("inf")}, {"d": 2.0}, {"bf": 0.5}, {"k_des": 0.9},
])
def test_bad_dimensions_fail_before_analysis(tmp_path, calls, change):
    path = write(tmp_path / "bad.yaml", {"SYN10x1": {**ROW, **change}})
    with pytest.raises(ValueError):
        section_catalog.compute_catalog_section("SYN10x1", catalog_path=path)
    assert calls[0] == []


def test_missing_dimension_is_named(tmp_path, calls):
    row = {key: value for key, value in ROW.items() if key != "k_des"}
    path = write(tmp_path / "bad.yaml", {"SYN10x1": row, "SYN12x1": 4})
    with pytest.raises(ValueError, match="lacks k_des"):
        section_catalog.compute_catalog_section("SYN10x1", catalog_path=path)
    with pytest.raises(ValueError, match="must be a mapping"):
        section_catalog.compute_catalog_section("SYN12x1", catalog_path=path)


@pytest.mark.parametrize("mesh_size", [0, -1, float("nan"), True, "10"])
def test_bad_mesh_area_is_rejected(catalog, calls, mesh_size):
    with pytest.raises(ValueError, match="mesh_size"):
        section_catalog.compute_catalog_section(
            "SYN10x1", catalog_path=catalog, mesh_size=mesh_size
        )
    assert calls[0] == []


@pytest.mark.parametrize("designation", [None, 14, " "])
def test_designation_must_be_text(catalog, calls, designation):
    with pytest.raises(ValueError, match="designation"):
        section_catalog.compute_catalog_section(designation, catalog_path=catalog)


def test_repository_catalogue_row_computes():
    """End to end on a committed row: area against three rectangles plus fillets.

    Four root fillets add (4 - pi) r^2 in total, so the area is
    2 bf tf + (d - 2 tf) tw + (4 - pi) r^2.
    """
    path = ROOT / "data" / "aisc_shapes.yaml"
    row = section_catalog.load_shapes(path)["W14x90"]
    r = row["k_des"] - row["tf"]
    area_in2 = (2 * row["bf"] * row["tf"] + (row["d"] - 2 * row["tf"]) * row["tw"]
                + (4 - 3.141592653589793) * r**2)
    result = section_catalog.compute_catalog_section(
        "w14x90", catalog_path=path, mesh_size=200
    )
    assert result.label == "W14x90"
    assert result.area == pytest.approx(area_in2 * 25.4**2, rel=1e-3)


@pytest.mark.parametrize("function,args", [
    (sections.compute_chs, (100, 60)),
    (sections.compute_rhs, (100, 60, 35, 0)),
])
def test_hollow_section_needs_positive_bore(function, args):
    with pytest.raises(ValueError, match="wall"):
        function(*args)


@pytest.mark.parametrize("depth,width", [(4, 2), (3, 4)])
def test_fillet_must_fit_outstand_and_clear_depth(tmp_path, depth, width):
    row = dict(d=depth, bf=width, tf=0.4, tw=0.2, k_des=1.6)
    path = write(tmp_path / "shapes.yaml", {"SYN": row})
    with pytest.raises(ValueError, match="fillet"):
        section_catalog.compute_catalog_section("SYN", catalog_path=path)


def test_translated_section_weak_axis():
    pytest.importorskip("sectionproperties")
    x = 10_000_000
    result = sections.compute_custom([(x, 0), (x + 3, 0), (x + 3, 100), (x, 100)])
    assert result.iyy == pytest.approx(100 * 3**3 / 12)
    assert result.sy == pytest.approx(225 / 1.5)
