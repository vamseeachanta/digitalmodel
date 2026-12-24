"""A hostile table: the lookup core trusts only what it can check (pilot P72)."""

from __future__ import annotations

import math

import pytest

from digitalmodel.lookup import Table, lookup, sweep


def hostile(x, y, c=0.0):
    return {
        "z": 2.0 * x + 3.0 * y + c,
        "ok": x < 0.5,  # bool output not listed as a flag
        "mode": "elastic" if x < 0.5 else "plastic",  # text output not listed
        "step": 1.0 if y < 0.5 else 2.0,  # regime number, listed as a flag below
        "v": math.nan if (x > 0.9 and y > 0.9) else x,  # a refusal in one corner
    }


GRID = {"x": [0.0, 0.25, 0.75, 1.0], "y": [0.0, 0.25, 0.75, 1.0]}


@pytest.fixture
def table():
    return sweep(hostile, GRID, {"c": 1.0}, flags=["step"], refine=False)


def test_unlisted_bool_and_text_outputs_are_flags_never_interpolated(table):
    assert table.flags == ["step", "ok", "mode"]
    assert table.outputs == ["z", "v"]
    r = lookup(table, {"x": 0.5, "y": 0.0})
    assert set(r.flag_boundary) == {"ok", "mode"} and not r.trusted
    assert "ok" not in r.values and "mode" not in r.values
    assert lookup(table, {"x": 0.1, "y": 0.0}).flags == {"step": 1.0, "ok": True, "mode": "elastic"}


def test_a_step_column_listed_as_a_flag_is_compared_by_value(table):
    r = lookup(table, {"x": 0.1, "y": 0.5})
    assert r.flag_boundary == ["step"] and not r.trusted


def test_a_nan_corner_of_a_requested_output_is_not_trusted(table):
    r = lookup(table, {"x": 0.9, "y": 0.9}, ["v"])
    assert r.nan_outputs == ["v"] and not r.trusted
    # Another output of the same cell is unaffected.
    assert lookup(table, {"x": 0.9, "y": 0.9}, ["z"]).trusted
    # A point on a node takes no weight from the NaN corner.
    assert lookup(table, {"x": 0.75, "y": 0.9}, ["v"]).trusted


def test_an_input_the_table_does_not_cover_is_refused(table):
    with pytest.raises(ValueError, match="neither swept nor fixed"):
        lookup(table, {"x": 0.1, "y": 0.1, "depth": 100.0})
    with pytest.raises(ValueError, match="fixed value"):
        lookup(table, {"x": 0.1, "y": 0.1, "c": 2.0})
    assert lookup(table, {"x": 0.1, "y": 0.1, "c": 1.0}).values["z"] == pytest.approx(1.5)


def test_a_duplicate_output_name_is_dropped():
    rows = [{"x": x, "z": 2.0 * x} for x in (0.0, 1.0)]
    t = Table(rows, axes={"x": [0.0, 1.0]}, outputs=["z", "z"])
    assert t.outputs == ["z"]
    assert lookup(t, {"x": 0.5}, ["z", "z"]).values["z"] == pytest.approx(1.0)
