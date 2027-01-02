"""Cited study ranges over the named-field SCR installations (#7289)."""

from __future__ import annotations

import copy
from datetime import datetime, timedelta
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.data_systems.engineering_databases import load_scr_field_installations
from digitalmodel.data_systems.scr_cases import cited_field_installation_ranges

DATA = Path(__file__).resolve().parents[2] / "data" / "scr_field_installations"


@pytest.fixture()
def rows() -> list[dict]:
    return load_scr_field_installations(DATA)


def test_ranges_over_the_two_named_fields(rows) -> None:
    result = cited_field_installation_ranges(rows)
    # Auger 2860 ft and Independence Hub 8000 ft (TA&R 572, p. 23), x 0.3048.
    assert result["water_depth_m"] == pytest.approx((871.728, 2438.4), rel=1e-12)
    # Auger 12 in (p. 23); Independence Hub gives no size.
    assert result["nominal_size_in"] == (12.0, 12.0)
    assert result["nominal_size_row_count"] == 1
    assert result["host_types"] == ("semisubmersible", "tlp")
    assert result["riser_types"] == ("export", "production")
    assert result["top_terminations"] == ("flex_joint",)
    assert result["fields"] == ("Auger", "Independence Hub")
    assert result["row_count"] == 2
    assert set(result["not_established"]) == {"wall_thickness_m",
                                               "hang_off_angle_from_vertical_deg"}


def test_rows_are_not_changed(rows) -> None:
    before = copy.deepcopy(rows)
    cited_field_installation_ranges(rows)
    assert rows == before


def test_numpy_scalars_and_a_single_row(rows) -> None:
    row = {**rows[0], "water_depth_m": np.float32(871.728), "nominal_size_in": np.int32(12)}
    result = cited_field_installation_ranges([row])
    assert result["water_depth_m"] == pytest.approx((871.728, 871.728), rel=1e-6)
    assert result["nominal_size_in"] == (12.0, 12.0)
    assert isinstance(result["nominal_size_in"][0], float)


def test_no_row_with_a_size_gives_none(rows) -> None:
    result = cited_field_installation_ranges([rows[1]])
    assert result["nominal_size_in"] is None
    assert result["nominal_size_row_count"] == 0


@pytest.mark.parametrize("rows_in", [[], "rows", {"id": "x"}, None])
def test_refuses_empty_or_non_sequence_rows(rows_in) -> None:
    with pytest.raises((TypeError, ValueError)):
        cited_field_installation_ranges(rows_in)


BAD = [True, np.bool_(True), float("nan"), float("inf"), None, "871.7", 1 + 0j,
       timedelta(1), datetime(2020, 1, 1), np.ma.masked, 0.0, -1.0]


@pytest.mark.parametrize("index", [0, -1])
@pytest.mark.parametrize("value", BAD)
def test_refuses_bad_water_depth_in_first_and_last_row(rows, index, value) -> None:
    rows[index] = {**rows[index], "water_depth_m": value}
    with pytest.raises((TypeError, ValueError)):
        cited_field_installation_ranges(rows)


@pytest.mark.parametrize("value", [v for v in BAD if v is not None])
def test_refuses_bad_nominal_size(rows, value) -> None:
    rows[0] = {**rows[0], "nominal_size_in": value}
    with pytest.raises((TypeError, ValueError)):
        cited_field_installation_ranges(rows)


def test_refuses_a_missing_water_depth(rows) -> None:
    del rows[-1]["water_depth_m"]
    with pytest.raises(ValueError, match="water_depth_m"):
        cited_field_installation_ranges(rows)


@pytest.mark.parametrize("key", ["host_type", "riser_type", "field"])
@pytest.mark.parametrize("value", [None, "", 3, True, "  "])
def test_refuses_malformed_text(rows, key, value) -> None:
    rows[-1] = {**rows[-1], key: value}
    with pytest.raises((TypeError, ValueError)):
        cited_field_installation_ranges(rows)


def test_refuses_a_non_mapping_row(rows) -> None:
    with pytest.raises(TypeError):
        cited_field_installation_ranges([rows[0], "row"])
