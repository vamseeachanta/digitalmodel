# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""flange_rating refuses relabelled classes, huge integers and non-mapping rows (#7112, F7 to F9)."""

import pytest

from digitalmodel.process_piping.flange_rating import (
    rated_pressure, rating_table_from_mapping, select_class,
)

ROW = {"temperatures_f": [100.0, 200.0, 300.0], "pressures_psig": [300.0, 260.0, 230.0]}
BASE = {"edition": "synthetic edition", "lowest_row": "-20 to 100 F", "group": "S1",
        "source": "synthetic table, report revision F", "classes": {150: ROW}}


@pytest.mark.parametrize("key", [150.5, True, False, 0, -150, "150.5", "x"])
def test_class_key_that_is_not_a_positive_integer_is_refused(key):
    # Before the fix: 150.5 was truncated to Class 150, True read as Class 1 and
    # -150 kept as a class, so a typed-table error relabelled a rating silently.
    with pytest.raises(ValueError, match="pressure class"):
        rating_table_from_mapping({**BASE, "classes": {key: ROW}})


@pytest.mark.parametrize("key", [150, "150", 150.0])
def test_integer_class_key_is_kept(key):
    assert list(rating_table_from_mapping({**BASE, "classes": {key: ROW}}).classes) == [150]


def test_huge_integer_temperature_is_value_error():
    # Before the fix: OverflowError: int too large to convert to float.
    table = rating_table_from_mapping(BASE)
    with pytest.raises(ValueError, match="too large for a float"):
        rated_pressure(table, 150, 10**400)
    with pytest.raises(ValueError, match="too large for a float"):
        select_class(table, 100.0, 10**400)


def test_huge_integer_table_value_is_value_error():
    row = {"temperatures_f": [100.0, 10**400], "pressures_psig": [300.0, 260.0]}
    with pytest.raises(ValueError, match="too large for a float"):
        rating_table_from_mapping({**BASE, "classes": {150: row}})


@pytest.mark.parametrize("row", [[300.0], "300", None])
def test_class_row_that_is_not_a_mapping_is_refused(row):
    # Before the fix: AttributeError: 'list' object has no attribute 'get'.
    with pytest.raises(ValueError, match="Class 150 row must be a mapping"):
        rating_table_from_mapping({**BASE, "classes": {150: row}})


def test_class_given_twice_is_refused():
    # 150 and "150" are two mapping keys for one class; the second would replace the first.
    with pytest.raises(ValueError, match="Class 150 is given twice"):
        rating_table_from_mapping({**BASE, "classes": {150: ROW, "150": ROW}})
