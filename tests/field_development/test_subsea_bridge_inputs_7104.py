"""Review of ``field_development.subsea_bridge`` (#7104): catalog inputs and deltas.

Comparators are hand values. A water depth is a positive length, a
nameplate capacity is a count of barrels per day (zero or more), and a
start-up year is a whole number. Before the fix the catalog kept a
negative depth and capacity, and the loaders turned 85000.7 bopd into
85000 and 2019.5 into 2019 without a word.
"""

from __future__ import annotations

import json

import pytest

from digitalmodel.field_development.subsea_bridge import GoMField, SubseaFieldCatalog


def _entry(**overrides):
    entry = {"name": "A", "operator": "Op", "water_depth_m": 1500.0, "host": "Spar",
             "year": 2010, "capacity_bopd": 80000}
    entry.update(overrides)
    return entry


def _field(**overrides):
    return GoMField(**_entry(**overrides))


@pytest.mark.parametrize("depth", [0.0, -100.0])
def test_catalog_refuses_non_positive_water_depth(depth):
    with pytest.raises(ValueError, match="water_depth_m"):
        SubseaFieldCatalog([_field(water_depth_m=depth)])


@pytest.mark.parametrize("capacity", [-1, True, 85000.7])
def test_catalog_refuses_capacity_that_is_not_a_count(capacity):
    with pytest.raises(ValueError, match="capacity_bopd"):
        SubseaFieldCatalog([_field(capacity_bopd=capacity)])


@pytest.mark.parametrize("year", [2019.5, True])
def test_catalog_refuses_year_that_is_not_whole(year):
    with pytest.raises(ValueError, match="year"):
        SubseaFieldCatalog([_field(year=year)])


@pytest.mark.parametrize("key, value", [("capacity_bopd", 85000.7), ("year", 2019.5),
                                        ("capacity_bopd", True)])
def test_loaders_do_not_truncate(tmp_path, key, value):
    data = {"gom_fields": [_entry(**{key: value})]}
    with pytest.raises(ValueError, match=key):
        SubseaFieldCatalog.from_dict(data)
    path = tmp_path / "scan.json"
    path.write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(ValueError, match=key):
        SubseaFieldCatalog.from_json(path)


def test_loaders_keep_whole_numbers_written_as_floats(tmp_path):
    # 85000.0 is a whole count: the loaders keep it as the int 85000.
    data = {"gom_fields": [_entry(capacity_bopd=85000.0, year=2010.0)]}
    field = SubseaFieldCatalog.from_dict(data).fields[0]
    assert field.capacity_bopd == 85000 and isinstance(field.capacity_bopd, int)
    assert field.year == 2010 and isinstance(field.year, int)


def test_capacity_delta_rounds_the_target_instead_of_truncating():
    catalog = SubseaFieldCatalog([_field(capacity_bopd=100000)])
    # |100000 - 99999.6| = 0.4 bopd, which rounds to 0; truncation gave |100000 - 99999| = 1.
    assert catalog.find_gom_analogue(1500, 99999.6).capacity_delta_bopd == 0
    # |100000 - 100002.7| = 2.7 bopd, which rounds to 3; truncation gave 2.
    assert catalog.find_gom_analogue(1500, 100002.7).capacity_delta_bopd == 3


def test_valid_catalog_is_unchanged():
    catalog = SubseaFieldCatalog([_field(), _field(name="B", water_depth_m=2500.0, capacity_bopd=0)])
    match = catalog.find_gom_analogue(1500, 80000)
    assert match.field.name == "A" and match.score == 1.0
    assert match.depth_delta_m == 0.0 and match.capacity_delta_bopd == 0
