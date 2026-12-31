"""Code-review findings for the materials module report (#7119)."""

import importlib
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


# Follow-up to #7197 (after-merge read): ``LinePipe`` never checked its own
# ``nps`` field, so ``LinePipe(nps=True)`` was labelled "NPS 1" and
# ``nps=nan`` "NPS nan". The lookups used an ``isinstance(numbers.Real)``
# test, which lets ``np.timedelta64`` (a NumPy integer) through.
np = pytest.importorskip("numpy")
import datetime  # noqa: E402
import decimal  # noqa: E402
import fractions  # noqa: E402

_STD10 = {"od_in": 10.75, "wt_in": 0.365, "schedule": "STD"}

# Refused for every numeric input: booleans, NumPy booleans, masked entries,
# None, time values, complex values, text, and arrays with a dimension.
_NOT_REAL = [
    True, np.True_, np.array(True), np.ma.masked, np.ma.array(10.0, mask=True),
    None, datetime.timedelta(days=1), datetime.datetime(2026, 12, 25),
    datetime.date(2026, 12, 25), datetime.time(1), np.timedelta64(10, "D"),
    np.datetime64("2026-12-25"), 10 + 0j, np.complex128(10), "10", "",
    np.array([10.0]),
]
_NOT_FINITE = [math.nan, math.inf, -math.inf, np.float64("nan")]


@pytest.mark.parametrize("value", [v for v in _NOT_REAL if v is not None],
                         ids=repr)
def test_linepipe_nps_field_refuses_non_real(value):
    with pytest.raises(TypeError, match="nps"):
        LinePipe(grade=get("X52"), nps=value, **_STD10)


@pytest.mark.parametrize("value", _NOT_FINITE + [0, -10.0], ids=repr)
def test_linepipe_nps_field_refuses_non_positive_or_non_finite(value):
    with pytest.raises(ValueError, match="nps"):
        LinePipe(grade=get("X52"), nps=value, **_STD10)


def test_linepipe_nps_field_must_match_catalog_od():
    # NPS 7 is not in ASME B36.10M; NPS 1 has OD 1.315 in, not 10.75 in.
    with pytest.raises(ValueError, match="nps"):
        LinePipe(grade=get("X52"), nps=7.0, **_STD10)
    with pytest.raises(ValueError, match="nps"):
        LinePipe(grade=get("X52"), nps=1, **_STD10)


@pytest.mark.parametrize("value", [10, 10.0, np.int64(10), np.uint8(10),
                                   np.float32(10), fractions.Fraction(10),
                                   decimal.Decimal("10"), np.array(10)],
                         ids=repr)
def test_linepipe_nps_field_accepts_real_numbers(value):
    pipe = LinePipe(grade=get("X52"), nps=value, **_STD10)
    assert pipe.nps == 10.0 and type(pipe.nps) is float
    assert pipe.api_5l_reference == "API 5L X52 line pipe, NPS 10 STD"


@pytest.mark.parametrize("field", ["od_in", "wt_in"])
@pytest.mark.parametrize("value", _NOT_REAL, ids=repr)
def test_linepipe_dimensions_refuse_non_real(field, value):
    kwargs = {"od_in": 10.75, "wt_in": 0.365, field: value}
    with pytest.raises(TypeError, match=field):
        LinePipe(grade=get("X52"), **kwargs)


@pytest.mark.parametrize("value", [None, "X52", 52, True])
def test_linepipe_grade_must_be_a_material_grade(value):
    with pytest.raises(TypeError, match="grade"):
        LinePipe(od_in=10.75, wt_in=0.365, grade=value)


@pytest.mark.parametrize("value", [True, 40, b"STD", np.str_("STD").encode()])
def test_linepipe_schedule_must_be_text(value):
    with pytest.raises(TypeError, match="schedule"):
        LinePipe(grade=get("X52"), nps=10.0, od_in=10.75, wt_in=0.365,
                 schedule=value)


@pytest.mark.parametrize("value", ["", "   "])
def test_linepipe_schedule_refuses_blank_text(value):
    with pytest.raises(ValueError, match="schedule"):
        LinePipe(grade=get("X52"), nps=10.0, od_in=10.75, wt_in=0.365,
                 schedule=value)


def test_linepipe_dimensions_are_stored_as_float():
    pipe = LinePipe(od_in=np.int64(10), wt_in=fractions.Fraction(1, 2),
                    grade=get("X52"))
    assert (pipe.od_in, pipe.wt_in) == (10.0, 0.5)
    assert type(pipe.od_in) is float and type(pipe.wt_in) is float


@pytest.mark.parametrize("value", [v for v in _NOT_REAL if v != ""], ids=repr)
@pytest.mark.parametrize("lookup", [od_for_nps, available_schedules,
                                    available_walls])
def test_nps_lookups_refuse_non_real(lookup, value):
    with pytest.raises(TypeError, match="nps"):
        lookup(value)


@pytest.mark.parametrize("value", _NOT_FINITE + [0, -1.0], ids=repr)
@pytest.mark.parametrize("lookup", [od_for_nps, available_schedules,
                                    available_walls])
def test_nps_lookups_refuse_non_positive_or_non_finite(lookup, value):
    # NaN gave [] from available_schedules/available_walls, not an error.
    with pytest.raises(ValueError, match="nps"):
        lookup(value)


@pytest.mark.parametrize("value", [np.timedelta64(10, "D"), math.nan, 0])
def test_schedule_lookup_refuses_bad_nps(value):
    with pytest.raises((TypeError, ValueError), match="nps"):
        wt_for_schedule(value, "STD")


@pytest.mark.parametrize("value", [None, 40, True, b"STD"])
def test_schedule_lookup_refuses_non_text_schedule(value):
    with pytest.raises(TypeError, match="schedule"):
        wt_for_schedule(10.0, value)


def test_lookup_range_ends_and_numpy_types():
    assert od_for_nps(0.125) == 0.405 and od_for_nps(80) == 80.0
    assert od_for_nps(np.int64(10)) == od_for_nps(decimal.Decimal(10)) == 10.75
    assert wt_for_schedule(np.float32(0.125), "STD") == 0.068
    assert available_walls(np.int64(80)) == []
    pipe = line_pipe("X52", nps=np.int64(10), schedule="STD")
    assert pipe.api_5l_reference == "API 5L X52 line pipe, NPS 10 STD"
    assert pipe.weight_lb_ft == pytest.approx(40.526170, abs=5e-7)


# Second read of #7706. A catalog label must describe the supplied product.
def test_direct_linepipe_refuses_non_api_grade():
    with pytest.raises(ValueError, match="API 5L"):
        LinePipe(grade=get("S355"), nps=10, **_STD10)


@pytest.mark.parametrize("nps,schedule,wall", [
    (None, "STD", 0.365), (10, "unknown", 0.365), (10, "STD", 0.500),
])
def test_direct_linepipe_refuses_unverified_schedule(nps, schedule, wall):
    with pytest.raises(ValueError, match="schedule"):
        LinePipe(10.75, wall, get("X52"), nps, schedule)


@pytest.mark.parametrize("od,wall", [
    (1e308, 0.365), (1e154, 4e153), (10.75, math.ulp(0.0)), (1e-160, 4e-161),
])
def test_dimensions_must_give_representable_weight_and_bore(od, wall):
    with pytest.raises(ValueError, match="od_in.*wt_in"):
        LinePipe(od, wall, get("X52"))


@pytest.mark.parametrize("lookup", [
    od_for_nps, available_schedules, available_walls,
    lambda n: wt_for_schedule(n, "STD"),
    lambda n: LinePipe(grade=get("X52"), nps=n, **_STD10),
])
def test_nps_cannot_round_onto_catalog_size(lookup):
    size = decimal.Decimal("10.00000000000000001")
    assert size != 10 and float(size) == 10
    with pytest.raises(ValueError, match="nps"):
        lookup(size)


def test_oversized_non_text_inputs_still_name_the_field():
    huge = 10**5000
    with pytest.raises(TypeError, match="grade"):
        LinePipe(10.75, 0.365, huge)
    with pytest.raises(TypeError, match="schedule"):
        LinePipe(10.75, 0.365, get("X52"), 10, huge)
    with pytest.raises(TypeError, match="schedule"):
        wt_for_schedule(10, huge)


@pytest.mark.parametrize("grade", [None, True, math.nan, []])
def test_factory_invalid_grade_type_names_input(grade):
    with pytest.raises(TypeError, match="grade"):
        line_pipe(grade, nps=10, schedule="STD")


@pytest.mark.parametrize("od,wall", [
    (273.05 / 25.4, 0.365),
    (10.75, 9.271 / 25.4),
    (273.05 / 25.4, 9.271 / 25.4),
])
def test_direct_linepipe_stores_catalog_dimensions_after_mm_conversion(od, wall):
    # NPS 10 STD in the materials report, section 5.
    pipe = LinePipe(od, wall, get("X52"), 10, "STD")
    assert (pipe.od_in, pipe.wt_in) == (10.75, 0.365)
    assert pipe == line_pipe("X52", nps=10, schedule="STD")


def test_converted_od_preserves_explicit_wall_and_positive_bore_limit():
    wall = 9.271 / 25.4
    pipe = LinePipe(273.05 / 25.4, wall, get("X52"), 10)
    assert (pipe.od_in, pipe.wt_in) == (10.75, wall)
    with pytest.raises(ValueError, match="wt_in"):
        LinePipe(273.05 / 25.4, 10.75 / 2, get("X52"), 10)
