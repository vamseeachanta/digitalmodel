"""Code-review findings for the materials module report (#7119)."""

import math

import pytest

from digitalmodel.materials import (
    LinePipe,
    available_schedules,
    available_walls,
    get,
    line_pipe,
    od_for_nps,
    wt_for_schedule,
)
import importlib

line_pipe_module = importlib.import_module("digitalmodel.materials.line_pipe")


# F1: a boolean was read as a number. ``True == 1.0`` and ``hash(True) ==
# hash(1.0)``, so ``nps=True`` found NPS 1 in the catalog, and ``od_in=True``
# built a 1 in pipe.
@pytest.mark.parametrize("lookup", [od_for_nps, available_schedules,
                                    available_walls])
def test_boolean_nps_is_refused_by_catalog_lookups(lookup):
    with pytest.raises(TypeError, match="nps"):
        lookup(True)


def test_boolean_nps_is_refused_by_schedule_lookup():
    with pytest.raises(TypeError, match="nps"):
        wt_for_schedule(True, "STD")


def test_boolean_nps_is_refused_by_line_pipe():
    with pytest.raises(TypeError, match="nps"):
        line_pipe("X52", nps=True, schedule="STD")


@pytest.mark.parametrize("field,value", [
    ("od_in", True), ("wt_in", True), ("od_in", "10.75"), ("wt_in", None),
])
def test_non_numeric_geometry_is_refused(field, value):
    kwargs = {"od_in": 10.75, "wt_in": 0.365, field: value}
    with pytest.raises(TypeError, match=field):
        LinePipe(grade=get("X52"), **kwargs)


def test_integer_geometry_is_still_accepted():
    pipe = line_pipe("X52", nps=10, od_in=None, schedule="STD")
    assert pipe.od_in == 10.75
    assert line_pipe("X52", od_in=10, wt_in=1).id_in == 8.0


# F2: a grade from another product standard was labelled API 5L line pipe.
@pytest.mark.parametrize("name", ["S355", "AH36", "Grade A", "TP316L", "S32205"])
def test_non_api_grade_is_refused_as_line_pipe(name):
    with pytest.raises(ValueError, match="API 5L"):
        line_pipe(name, nps=10.0, schedule="STD")


def test_api_grade_reference_is_unchanged():
    pipe = line_pipe("X52", nps=10.0, schedule="STD")
    assert pipe.api_5l_reference == "API 5L X52 line pipe, NPS 10 STD"


# F3: the docstring weight coefficient matches the code's own density basis.
def test_docstring_weight_coefficient_matches_density_basis():
    coeff = (math.pi * 0.0254 ** 2 * 7850.0
             * line_pipe_module._KG_M_TO_LB_FT)
    assert coeff == pytest.approx(10.6914, abs=5e-5)
    assert "10.691" in line_pipe_module.__doc__
    pipe = line_pipe("X52", od_in=10.0, wt_in=1.0)
    assert pipe.weight_lb_ft == pytest.approx(coeff * 1.0 * 9.0, rel=1e-12)
