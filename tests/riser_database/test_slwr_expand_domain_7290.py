"""Input domain of the SLWR case expander (#7290).

``expand_cases`` takes water depths, wave heights and periods and contents
densities as Python or NumPy real scalars, checked with
``digitalmodel.common.validate.positive``. A depth equal to the row's cited
depth within rel_tol 1e-9 (for example 2950 ft built as 2950 * 0.3048) keeps
the cited layout, as does a wave equal to the cited wave.
"""

from __future__ import annotations

import datetime
import math

import numpy as np
import pytest

from digitalmodel.riser_database.slwr_cases import DATABASE_DIR, expand_cases, load_slwr_rows

WAVE = {"name": "source", "height_m": 7.62, "period_s": 18.0}
OIL = {"name": "operating", "density_kg_m3": None}


@pytest.fixture(scope="module")
def rows():
    return load_slwr_rows(DATABASE_DIR)


def _one(rows, depth=1500.0, wave=None, density=None):
    return expand_cases(rows, water_depths_m=[depth], waves=[wave or WAVE],
                        contents=[{"name": "c", "density_kg_m3": density}])[0]


@pytest.mark.parametrize("depth", [np.int32(1500), np.int64(1500), np.float32(1500),
                                   np.float64(1500), 1500, 1500.0])
def test_numpy_depths_match_python_float(rows, depth):
    case = _one(rows, depth)
    reference = _one(rows, 1500.0)
    assert case == reference
    assert case["case_id"].endswith("_d1500_source_c")
    assert type(case["environment"]["water_depth_m"]) is float


def test_numpy_integer_depth_range(rows):
    depths = np.arange(1000, 3001, 1000, dtype=np.int32)
    cases = expand_cases(rows, water_depths_m=depths, waves=[WAVE], contents=[OIL])
    assert [c["environment"]["water_depth_m"] for c in cases] == [1000.0, 2000.0, 3000.0]


@pytest.mark.parametrize("field", ["height_m", "period_s"])
@pytest.mark.parametrize("make", [np.int32, np.float32, np.float64])
def test_numpy_wave_values_are_stored_as_float(rows, field, make):
    value = {"height_m": 8, "period_s": 18}[field]
    wave = {**WAVE, field: make(value)}
    stored = _one(rows, wave=wave)["environment"]["waves"][field]
    assert type(stored) is float and stored == float(value)


@pytest.mark.parametrize("density", [np.int32(900), np.float64(900.0)])
def test_numpy_contents_density(rows, density):
    stored = _one(rows, density=density)["materials"]["contents"]["density_kg_m3"]
    assert type(stored) is float and stored == 900.0


BAD = [True, np.bool_(False), None, float("nan"), float("inf"), -1.0, 0, 1 + 0j,
       "1500", datetime.timedelta(1), datetime.datetime(2026, 1, 1),
       np.ma.masked_array([1.0], mask=[True])[0], [1500.0]]


@pytest.mark.parametrize("bad", BAD, ids=repr)
def test_bad_depth_refused(rows, bad):
    with pytest.raises((TypeError, ValueError), match="water_depths_m"):
        _one(rows, depth=bad)


@pytest.mark.parametrize("bad", BAD, ids=repr)
@pytest.mark.parametrize("field", ["height_m", "period_s"])
def test_bad_wave_refused(rows, bad, field):
    with pytest.raises((TypeError, ValueError), match=f"wave {field}"):
        _one(rows, wave={**WAVE, field: bad})


@pytest.mark.parametrize("bad", [b for b in BAD if b is not None] + ["seawaters"], ids=repr)
def test_bad_density_refused(rows, bad):
    with pytest.raises((TypeError, ValueError), match="contents density_kg_m3"):
        _one(rows, density=bad)


def test_missing_wave_field_refused(rows):
    with pytest.raises(KeyError):
        _one(rows, wave={"name": "x", "height_m": 1.0})


def test_depth_built_in_feet_keeps_the_cited_layout(rows):
    cited = rows[0]["water_depth_m"]
    depth = 2950 * 0.3048  # 899.1600000000001 against the cited 899.16
    assert depth != cited and math.isclose(depth, cited, rel_tol=1e-9)
    case = _one(rows, depth)
    assert case["geometry"]["depth_scaling"] == "none: cited layout"
    assert case["geometry"] == _one(rows, cited)["geometry"]


def test_depth_just_off_the_cited_depth_is_scaled(rows):
    cited = rows[0]["water_depth_m"]
    case = _one(rows, cited * (1 + 1e-6))
    assert case["geometry"]["depth_scaling"].startswith("sections after the flex joint")


def test_wave_built_in_feet_is_the_cited_wave(rows):
    wave = {"name": "ft", "height_m": 25 * 0.3048 * (1 + 1e-12), "period_s": 18}
    assert _one(rows, wave=wave)["environment"]["wave_source"] == "cited: row source environment"
    off = {"name": "ft", "height_m": 7.62 * (1 + 1e-6), "period_s": 18}
    assert _one(rows, wave=off)["environment"]["wave_source"] == "parametric input, not site data"


def test_depths_equal_within_tolerance_are_duplicates(rows):
    with pytest.raises(ValueError, match="unique"):
        expand_cases(rows, water_depths_m=[899.16, 2950 * 0.3048], waves=[WAVE], contents=[OIL])
    with pytest.raises(ValueError, match="unique"):
        expand_cases(rows, water_depths_m=[1500, np.int32(1500)], waves=[WAVE], contents=[OIL])


def test_first_and_last_depth_of_the_range(rows):
    depths = [500.0, 899.16, 3000.0]
    cases = expand_cases(rows, water_depths_m=depths, waves=[WAVE], contents=[OIL])
    assert [c["environment"]["water_depth_m"] for c in cases] == depths
    assert cases[0]["geometry"]["total_length_m"] < cases[-1]["geometry"]["total_length_m"]
