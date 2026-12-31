"""full_factorial axis values: NumPy scalars become plain values, the rest are refused.

Follow-up to #7347 (after-merge read, point 1). Before this, a date or a NumPy
integer crashed the case-ID hash with a bare TypeError, and a NumPy float went
through to dump_yaml, which raised RepresenterError.
"""
import copy
import datetime
import decimal
import fractions
import math

import numpy as np
import pytest
import yaml

from digitalmodel.parametrics.case_spec import CaseSpecError, dump_yaml, full_factorial

BASE = yaml.safe_load("""
case_id: scr-base
basis: {status: synthetic, statement: generic}
structure: {type: scr}
line_types: [{od: 0.3239}, {od: 0.2731}]
environment: {water_depth_m: 1000.0, wave: {hs_m: 2.0}}
soil: {}
load_case: {name: operating, start: 2026-01-01}
analysis: {}
""")
DEPTH = "environment.water_depth_m"


def _depths(cases):
    return [c["environment"]["water_depth_m"] for c in cases]


def test_np_arange_axis_gives_python_ints_and_the_same_ids_as_a_list():
    cases = full_factorial(BASE, {DEPTH: list(np.arange(500, 1501, 500))})
    # 500, 1000, 1500: (1501 - 500) / 500 rounds up to 3 values.
    assert _depths(cases) == [500, 1000, 1500]
    assert all(type(d) is int for d in _depths(cases))
    plain = full_factorial(BASE, {DEPTH: [500, 1000, 1500]})
    assert [c["case_id"] for c in cases] == [c["case_id"] for c in plain]
    assert [c["case_id"] for c in cases] == ["scr-base-ea19ae4ae2", "scr-base-e63b2ec016",
                                             "scr-base-4dadb42d4c"]


def test_np_linspace_axis_writes_yaml_and_reads_back(tmp_path):
    cases = full_factorial(BASE, {DEPTH: list(np.linspace(500.0, 1500.0, 3))})
    assert all(type(d) is float for d in _depths(cases))
    out = dump_yaml(cases, tmp_path / "c.yml")
    back = yaml.safe_load(out.read_text(encoding="utf-8"))
    # linspace(500, 1500, 3) steps by (1500 - 500) / 2 = 500.
    assert [c["environment"]["water_depth_m"] for c in back] == [500.0, 1000.0, 1500.0]
    assert [c["parameters"][DEPTH] for c in back] == [500.0, 1000.0, 1500.0]
    plain = full_factorial(BASE, {DEPTH: [500.0, 1000.0, 1500.0]})
    assert [c["case_id"] for c in cases] == [c["case_id"] for c in plain]


@pytest.mark.parametrize("value,expected", [
    (np.float32(0.5), 0.5), (np.int32(7), 7), (np.uint8(3), 3),
    (np.array(2.5), 2.5), (decimal.Decimal("1.25"), 1.25), (fractions.Fraction(3, 4), 0.75),
], ids=repr)
def test_other_real_scalars_become_plain_python_numbers(value, expected, tmp_path):
    (case,) = full_factorial(BASE, {DEPTH: [value]})
    got = case["environment"]["water_depth_m"]
    assert got == expected and type(got) is type(expected)
    dump_yaml([case], tmp_path / "c.yml")


def test_nested_line_type_values_are_made_plain(tmp_path):
    (case,) = full_factorial(BASE, {"line_types.0": [{"od": np.float64(0.3239),
                                                       "layers": [np.int64(2), "steel"]}]})
    assert case["line_types"][0] == {"od": 0.3239, "layers": [2, "steel"]}
    dump_yaml([case], tmp_path / "c.yml")


class _Opaque:
    def __repr__(self):
        return "opaque"  # a fixed test ID: xdist workers must collect the same names


DATE_AXIS = yaml.safe_load("[2026-01-01, 2026-07-01]")


@pytest.mark.parametrize("bad", [
    DATE_AXIS[0], datetime.time(6, 0), datetime.datetime(2026, 1, 1, 6, 0),
    datetime.timedelta(hours=3), np.datetime64("2026-01-01"), np.timedelta64(3, "h"),
    True, np.bool_(False), None, math.nan, np.float64("nan"), math.inf, -np.inf,
    complex(1.0, 0.0), np.complex128(1.0), np.ma.masked,
    "", "   ", " 1000", "1000", "1e3", "nan", "bad\nvalue",
    decimal.Decimal("NaN"), _Opaque(), {1: 2.0}, {"od": math.nan}, [None],
], ids=repr)
def test_bad_axis_values_are_refused_with_the_axis_named(bad):
    with pytest.raises(CaseSpecError, match=r"environment\.water_depth_m"):
        full_factorial(BASE, {DEPTH: [1000.0, bad]})


def test_yaml_date_axis_is_refused_not_a_bare_type_error():
    with pytest.raises(CaseSpecError, match=r"load_case\.start.*date"):
        full_factorial(BASE, {"load_case.start": DATE_AXIS})


def test_masked_array_entries_are_refused():
    axis = list(np.ma.array([500.0, 1000.0], mask=[False, True]))
    with pytest.raises(CaseSpecError, match="water_depth_m"):
        full_factorial(BASE, {DEPTH: axis})


def test_numpy_and_python_copies_of_one_value_are_duplicates():
    with pytest.raises(CaseSpecError, match="duplicate"):
        full_factorial(BASE, {DEPTH: [1000, np.int64(1000)]})


@pytest.mark.parametrize("axes", [[(DEPTH, [1.0])], "axes", 3, True], ids=repr)
def test_axes_must_be_a_mapping(axes):
    with pytest.raises(CaseSpecError, match="axes"):
        full_factorial(BASE, axes)


@pytest.mark.parametrize("path", ["line_types.01", "line_types.\u00b2", "line_types.\u0661",
                                  "line_types. 1", "line_types.+1"], ids=repr)
def test_malformed_list_index_is_refused(path):
    with pytest.raises(CaseSpecError, match="no list item"):
        full_factorial(BASE, {path: [{"od": 0.2}]})


def test_plain_axes_keep_their_ids_and_the_base_is_unchanged():
    before = copy.deepcopy(BASE)
    cases = full_factorial(BASE, {DEPTH: [500.0, 1000.0], "load_case.name": ["operating",
                                                                             "extreme"]})
    assert len(cases) == 2 * 2 == 4
    # IDs recorded on main before this change: plain values hash as before.
    assert [c["case_id"] for c in cases] == ["scr-base-b6370dbc20", "scr-base-2eacad59c7",
                                             "scr-base-bbe726270b", "scr-base-7692397da0"]
    assert BASE == before
    assert cases[0]["load_case"]["start"] == datetime.date(2026, 1, 1)
