"""After-merge read of #7410: unique case IDs and YAML-safe cases from NumPy inputs."""
import datetime
import math
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.subsea.jumper_tools.jumper_cases import expand_cases

DIRECTORY = Path(__file__).resolve().parents[3] / "data/rigid_jumpers"
PIPE = {"name": "10in", "od_m": 0.2731, "wt_m": 0.0183}
SECTION = {"coating_thickness_m": 0.0, "pipe_density_kg_m3": 7850.0,
           "coating_density_kg_m3": 0.0, "contents_density_kg_m3": 1025.0,
           "water_density_kg_m3": 1025.0, "youngs_modulus_pa": 207e9,
           "gravity_m_s2": 9.80665, "source": "caller test inputs"}


def _cases(**kwargs):
    base = dict(families=["inverted_u"], pipes=[PIPE], spans_m=[20.0], leg_heights_m=[3.0],
                catalogue=DIRECTORY)
    return expand_cases(**{**base, **kwargs})


# Review point 1: distinct cases, one case_id.

def test_pipe_names_must_be_unique():
    pipes = [PIPE, {**PIPE, "wt_m": 0.0254}]
    with pytest.raises(ValueError, match="pipe names repeats '10in'"):
        _cases(pipes=pipes)


def test_close_spans_get_exact_ids():
    cases = _cases(spans_m=[20.5, 20.500001])
    assert [c["case_id"] for c in cases] == [
        "inverted_u-10in-s20.5-h3", "inverted_u-10in-s20.500001-h3"]
    # 3 + 20.5 + 3 = 26.5 and 3 + 20.500001 + 3 = 26.500001 m.
    assert cases[0]["geometry"]["length_m"] == pytest.approx(26.5, abs=1e-12)
    assert cases[1]["geometry"]["length_m"] == pytest.approx(26.500001, abs=1e-12)


def test_close_leg_heights_get_exact_ids():
    cases = _cases(leg_heights_m=[3.0, 3.0000001])
    assert [c["case_id"] for c in cases] == [
        "inverted_u-10in-s20-h3", "inverted_u-10in-s20-h3.0000001"]
    for case in cases:
        span, height = case["geometry"]["dimensions_m"]["span_m"], \
            case["geometry"]["dimensions_m"]["leg_height_m"]
        assert float(case["case_id"].split("-s")[1].split("-h")[0]) == span
        assert float(case["case_id"].split("-h")[1]) == height


@pytest.mark.parametrize("field,value", [
    ("spans_m", [20.0, 20.0]),
    ("leg_heights_m", [3.0, 3.0]),
    ("families", ["inverted_u", "inverted_u"]),
])
def test_repeated_matrix_values_are_refused(field, value):
    with pytest.raises(ValueError, match="repeats"):
        _cases(**{field: value})


def test_every_id_reads_back_to_its_values():
    spans = [20.0, 20.5, 20.500001, 1e-5, 123456789.0]
    cases = _cases(spans_m=spans, leg_heights_m=[3.0, 0.1 + 0.2])
    assert len({c["case_id"] for c in cases}) == len(cases) == 10
    assert cases[0]["case_id"] == "inverted_u-10in-s20-h3"
    assert cases[1]["case_id"] == "inverted_u-10in-s20-h0.30000000000000004"


# Review point 2: a case built from NumPy inputs dumps to plain YAML.

def test_case_from_numpy_inputs_dumps_to_yaml():
    # The review's repro: np.float64 fixed offset and water depth, np.str_ pipe name.
    cases = expand_cases(
        families=["u"],
        pipes=[{**PIPE, "name": np.str_("a")}],
        spans_m=[20.0],
        leg_heights_m=[3.0],
        fixed={"offset_m": np.float64(5.0)},
        water_depth_m=np.float64(1500.0),
        catalogue=DIRECTORY,
    )
    case = cases[0]
    assert yaml.safe_load(yaml.safe_dump(case)) == case
    geometry = case["geometry"]
    assert type(geometry["pipe"]["name"]) is str
    assert type(geometry["dimensions_m"]["offset_m"]) is float
    assert type(case["environment"]["water_depth_m"]) is float
    assert case["environment"]["water_depth_m"] == 1500.0
    assert geometry["dimensions_m"] == {"span_m": 20.0, "offset_m": 5.0}
    # Seabed U, span 20, offset 5: 5 + 20 + 5 = 30 m.
    assert geometry["length_m"] == pytest.approx(30.0)


def test_numpy_integer_and_float32_inputs_are_accepted():
    cases = expand_cases(
        families=["u"],
        pipes=[{"name": "a", "od_m": np.float64(0.2731), "wt_m": np.float32(0.0183)}],
        spans_m=np.arange(20, 40, 10),  # NumPy integers 20 and 30
        leg_heights_m=np.array([3.0]),
        fixed={"offset_m": np.int64(5)},
        section={**SECTION, "pipe_density_kg_m3": np.float64(7850.0),
                 "source": np.str_("caller test inputs")},
        bend_radius_m=np.int64(1),
        catalogue=DIRECTORY,
    )
    assert [c["case_id"] for c in cases] == ["u-a-s20", "u-a-s30"]
    # Seabed U, span 30, offset 5: 5 + 30 + 5 = 40 m.
    assert cases[1]["geometry"]["length_m"] == pytest.approx(40.0)
    assert cases[0]["geometry"]["pipe"]["wt_m"] == float(np.float32(0.0183))
    for case in cases:
        assert yaml.safe_load(yaml.safe_dump(case)) == case


# Accepted input domain: every refused kind of value, for every numeric input.

BAD_SCALARS = [
    True, np.bool_(True), math.nan, math.inf, None, np.timedelta64(3, "s"),
    datetime.timedelta(seconds=3), datetime.datetime(2026, 1, 1), np.datetime64("2026-01-01"),
    complex(4.0, 0.0), "4", np.ma.masked, np.ma.array(4.0, mask=True),
]


@pytest.mark.parametrize("bad", BAD_SCALARS, ids=repr)
@pytest.mark.parametrize("where", [
    "span", "height", "od", "wt", "fixed", "water", "bend", "section_positive",
    "section_non_negative",
])
def test_bad_scalars_are_refused_everywhere(where, bad):
    kwargs = {
        "span": dict(spans_m=[20.0, bad]),
        "height": dict(leg_heights_m=[bad]),
        "od": dict(pipes=[{**PIPE, "od_m": bad}]),
        "wt": dict(pipes=[{**PIPE, "wt_m": bad}]),
        "fixed": dict(families=["u"], fixed={"offset_m": bad}),
        "water": dict(water_depth_m=bad),
        "bend": dict(bend_radius_m=bad),
        "section_positive": dict(section={**SECTION, "youngs_modulus_pa": bad}),
        "section_non_negative": dict(section={**SECTION, "coating_thickness_m": bad}),
    }[where]
    if where in ("water", "bend") and bad is None:
        pytest.skip("None means the input is not given")
    with pytest.raises((TypeError, ValueError)):
        _cases(**kwargs)


@pytest.mark.parametrize("spans", [
    [math.nan, math.nan],                       # a fully missing column
    np.ma.array([20.0, 30.0], mask=[False, True]),
    np.array([20.0, 30.0]) + 0j,
    np.array([True, False]),
    np.array([20, 30], dtype="timedelta64[s]"),
    np.array(["2026-01-01"], dtype="datetime64[D]"),
    ["20", "30"],
    "20",
    20.0,
    [[20.0, 30.0]],
    [],
    [0.0],
    [-20.0],
])
def test_bad_span_arrays_are_refused(spans):
    with pytest.raises((TypeError, ValueError)):
        _cases(spans_m=spans)


@pytest.mark.parametrize("pipes", [
    [{**PIPE, "name": None}], [{**PIPE, "name": ""}], [{**PIPE, "name": " 10in"}],
    [{**PIPE, "name": 10}], [{**PIPE, "name": np.bool_(True)}], [PIPE["name"]], PIPE, [],
])
def test_bad_pipes_are_refused(pipes):
    with pytest.raises(ValueError):
        _cases(pipes=pipes)


@pytest.mark.parametrize("families", ["inverted_u", [True], [None], [""], ["inverted_u "]])
def test_bad_families_are_refused(families):
    with pytest.raises(ValueError):
        _cases(families=families)


@pytest.mark.parametrize("count", [0, True, np.bool_(True), 2.0, math.nan, None, "2",
                                   np.timedelta64(2)])
def test_bad_element_counts_are_refused(count):
    with pytest.raises(ValueError):
        _cases(elements_per_segment=count)


@pytest.mark.parametrize("fixed", [{True: 5.0}, {"": 5.0}, [("offset_m", 5.0)], "offset_m"])
def test_bad_fixed_mappings_are_refused(fixed):
    with pytest.raises(ValueError):
        _cases(families=["u"], fixed=fixed)
