"""Per-line tension utilisation at a prescribed offset (aceengineer-website#545).

Comparators use ``math`` only: the grounded catenary closed form
(Cable Structures (1981): X = L - s + x) and the code limits as numbers
(API RP 2SK (2005) §7.2 Table 5; DNV-OS-E301 (2010-10) Ch.2 Sec.2 Tables D1/D2
and C202/C203; DNV-OS-E301 (2021-07) Ch.2 Sec.2 Tables 1/2, assumed: the 2021
text was not checked).
"""

import datetime
from math import acosh, hypot, isclose, sqrt

import numpy as np

import pytest

from digitalmodel.subsea.mooring_analysis.line_utilisation import (
    LineInput,
    mooring_line_utilisation,
)

G = 9.81
DEPTH = 100.0
FAIRLEAD_Z = 0.0
LENGTH = 600.0
WEIGHT = 100.0  # kg/m submerged
MBS = 5000.0


def closed_form(horizontal_kn: float, rise: float = DEPTH - FAIRLEAD_Z):
    """Return (reach to anchor, fairlead tension) of a grounded catenary."""
    w = WEIGHT * G / 1000
    a = horizontal_kn / w
    s = sqrt(rise * (rise + 2 * a))
    x = a * acosh(1 + rise / a)
    return LENGTH - s + x, hypot(horizontal_kn, w * s)


REACH_200, TOP_200 = closed_form(200.0)
REACH_400, TOP_400 = closed_form(400.0)


def line(line_id, anchor_x, dynamic=0.0, capacity=None):
    return LineInput(
        line_id=line_id,
        fairlead_m=(0.0, 0.0, FAIRLEAD_Z),
        anchor_m=(anchor_x, 0.0, -DEPTH),
        length_m=LENGTH,
        submerged_weight_kg_per_m=WEIGHT,
        mbs_kn=MBS,
        dynamic_tension_kn=dynamic,
        capacity_kn=capacity,
    )


def two_lines(dynamic=0.0, capacity=None):
    # Anchors placed so the zero-offset horizontal tension is 200 kN in both.
    return [line("L1", REACH_200, dynamic, capacity), line("L2", -REACH_200, dynamic, capacity)]


def surge_to_400():
    # Surge away from L1's anchor until L1 carries 400 kN horizontal.
    return -(REACH_400 - REACH_200)


def test_fairlead_tension_matches_closed_form_at_offset():
    result = mooring_line_utilisation(
        lines=two_lines(), water_depth_m=DEPTH, offset_m=(surge_to_400(), 0.0),
        condition="intact", code="api-rp-2sk-2005", analysis="quasi-static",
    )
    l1 = result.lines[0]
    assert isclose(l1.pretension_kn, TOP_200, rel_tol=1e-7)
    assert isclose(l1.mean_tension_kn, TOP_400, rel_tol=1e-7)
    assert result.governing_line == "L1"


def test_api_intact_quasi_static_uses_50_percent_mbs():
    result = mooring_line_utilisation(
        lines=two_lines(), water_depth_m=DEPTH, offset_m=(surge_to_400(), 0.0),
        condition="intact", code="api-rp-2sk-2005", analysis="quasi-static",
    )
    l1 = result.lines[0]
    assert isclose(l1.utilisation, TOP_400 / (0.50 * MBS), rel_tol=1e-9)
    assert isclose(l1.margin_kn, MBS - TOP_400 / 0.50, rel_tol=1e-9)
    assert result.passes is True
    assert "Table 5" in l1.basis


def test_api_damaged_dynamic_removes_broken_line_and_adds_dynamic_part():
    result = mooring_line_utilisation(
        lines=two_lines(dynamic=150.0), water_depth_m=DEPTH, offset_m=(surge_to_400(), 0.0),
        condition="damaged", broken_line="L2", code="api-rp-2sk-2005", analysis="dynamic",
    )
    assert [r.line_id for r in result.lines] == ["L1"]
    l1 = result.lines[0]
    assert isclose(l1.max_tension_kn, TOP_400 + 150.0, rel_tol=1e-9)
    assert isclose(l1.utilisation, (TOP_400 + 150.0) / (0.80 * MBS), rel_tol=1e-9)
    assert result.broken_line == "L2"


def test_dnv_2010_uls_cc2_dynamic_factors_on_mean_and_dynamic():
    result = mooring_line_utilisation(
        lines=two_lines(dynamic=300.0), water_depth_m=DEPTH, offset_m=(surge_to_400(), 0.0),
        condition="intact", code="dnv-os-e301-2010", analysis="dynamic", consequence_class=2,
    )
    l1 = result.lines[0]
    demand = 1.40 * TOP_400 + 2.10 * 300.0
    assert isclose(l1.required_capacity_kn, demand / 0.95, rel_tol=1e-9)
    assert isclose(l1.utilisation, demand / (0.95 * MBS), rel_tol=1e-9)


def test_dnv_2021_splits_pretension_from_environmental_tension():
    result = mooring_line_utilisation(
        lines=two_lines(dynamic=300.0, capacity=4750.0), water_depth_m=DEPTH,
        offset_m=(surge_to_400(), 0.0), condition="intact", code="dnv-os-e301-2021",
        analysis="dynamic", consequence_class=1,
    )
    l1 = result.lines[0]
    environmental = TOP_400 + 300.0 - TOP_200
    demand = 1.20 * TOP_200 + 1.45 * environmental
    assert isclose(l1.required_capacity_kn, demand, rel_tol=1e-9)
    assert isclose(l1.utilisation, demand / 4750.0, rel_tol=1e-9)


@pytest.mark.parametrize(
    "kwargs, message",
    [
        (dict(condition="damaged"), "broken_line"),
        (dict(condition="intact", broken_line="L2"), "broken_line"),
        (dict(condition="damaged", broken_line="L9"), "L9"),
        (dict(condition="intact", code="dnv-os-e301-2021", analysis="dynamic",
              consequence_class=1), "capacity_kn"),
        (dict(condition="intact", code="dnv-os-e301-2021", analysis="quasi-static",
              consequence_class=1), "time-domain"),
        (dict(condition="intact", code="dnv-os-e301-2010", analysis="dynamic"),
         "consequence_class"),
        (dict(condition="intact", code="iso-19901-7"), "code"),
    ],
)
def test_rejects_inconsistent_inputs(kwargs, message):
    # A dynamic part on every line, so dynamic cases reach the check named.
    args = dict(lines=two_lines(dynamic=300.0), water_depth_m=DEPTH, offset_m=(0.0, 0.0),
                code="api-rp-2sk-2005", analysis="quasi-static")
    args.update(kwargs)
    with pytest.raises(ValueError, match=message):
        mooring_line_utilisation(**args)


def test_rejects_duplicate_line_ids():
    lines = [line("L1", REACH_200), line("L1", -REACH_200)]
    with pytest.raises(ValueError, match="unique"):
        mooring_line_utilisation(
            lines=lines, water_depth_m=DEPTH, condition="intact",
            code="api-rp-2sk-2005", analysis="quasi-static",
        )


# --- #7642 after-merge read -------------------------------------------------
# Hand numbers: TOP_400 = 400 + 0.981 x 100 = 498.1 kN (T = H + w z).


def _screen(lines, **kwargs):
    args = dict(lines=lines, water_depth_m=DEPTH, offset_m=(surge_to_400(), 0.0),
                condition="intact")
    args.update(kwargs)
    return mooring_line_utilisation(**args)


def _line(**fields):
    base = dict(line_id="L1", fairlead_m=(0.0, 0.0, FAIRLEAD_Z),
                anchor_m=(REACH_200, 0.0, -DEPTH), length_m=LENGTH,
                submerged_weight_kg_per_m=WEIGHT, mbs_kn=MBS)
    base.update(fields)
    return LineInput(**base)


def _pair(**fields):
    l2 = dict(fields, line_id="L2", anchor_m=(-REACH_200, 0.0, -DEPTH))
    if "line_id" in fields:
        l2["line_id"] = "L2"
    return [_line(**fields), _line(**l2)]


# Point 1: a dynamic analysis needs a dynamic tension on every screened line.
@pytest.mark.parametrize(
    "code, extra",
    [
        ("api-rp-2sk-2005", {}),
        ("dnv-os-e301-2010", {"consequence_class": 2}),
        ("dnv-os-e301-2021", {"consequence_class": 1}),
    ],
)
@pytest.mark.parametrize("dynamic", ["default", 0.0, 0])
def test_dynamic_analysis_refuses_missing_or_zero_dynamic_tension(code, extra, dynamic):
    fields = {} if dynamic == "default" else {"dynamic_tension_kn": dynamic}
    if code == "dnv-os-e301-2021":
        fields["capacity_kn"] = 4750.0
    with pytest.raises(ValueError, match="dynamic_tension_kn"):
        _screen(_pair(**fields), code=code, analysis="dynamic", **extra)


def test_api_repro_quasi_static_fails_and_dynamic_without_dynamic_part_is_refused():
    # MBS 905.64 kN: 498.1 / (0.50 x 905.64) = 498.1 / 452.82 = 1.1000 -> FAIL.
    lines = _pair(mbs_kn=905.64)
    result = _screen(lines, code="api-rp-2sk-2005", analysis="quasi-static")
    assert isclose(result.lines[0].utilisation, 498.1 / 452.82, rel_tol=1e-9)
    assert result.passes is False
    with pytest.raises(ValueError, match="dynamic_tension_kn"):
        _screen(lines, code="api-rp-2sk-2005", analysis="dynamic")


def test_quasi_static_default_dynamic_tension_is_zero():
    result = _screen(_pair(), code="api-rp-2sk-2005", analysis="quasi-static")
    assert result.lines[0].dynamic_tension_kn == 0.0
    assert isclose(result.lines[0].max_tension_kn, 498.1, rel_tol=1e-9)


# Point 2: capacity_kn is the C202 characteristic capacity for 2010 and is refused for API.
def test_dnv_2010_uses_supplied_characteristic_capacity():
    # 1.40 x 498.1 + 2.10 x 300 = 697.34 + 630 = 1327.34 kN > 1300 kN -> FAIL.
    result = _screen(_pair(dynamic_tension_kn=300.0, capacity_kn=1300.0),
                     code="dnv-os-e301-2010", analysis="dynamic", consequence_class=2)
    l1 = result.lines[0]
    assert isclose(l1.required_capacity_kn, 1327.34, rel_tol=1e-9)
    assert l1.capacity_kn == 1300.0
    assert isclose(l1.utilisation, 1327.34 / 1300.0, rel_tol=1e-9)  # 1.02103
    assert isclose(l1.margin_kn, -27.34, rel_tol=1e-9)
    assert l1.passes is False and result.passes is False
    assert "C202" in l1.basis


def test_dnv_2010_without_capacity_keeps_095_mbs():
    # (1.40 x 498.1 + 2.10 x 300) / 0.95 = 1397.2 kN against MBS 5000 kN.
    l1 = _screen(_pair(dynamic_tension_kn=300.0), code="dnv-os-e301-2010",
                 analysis="dynamic", consequence_class=2).lines[0]
    assert isclose(l1.required_capacity_kn, 1397.2, rel_tol=1e-9)
    assert isclose(l1.utilisation, 1397.2 / 5000.0, rel_tol=1e-9)
    assert "C203" in l1.basis


def test_api_refuses_capacity_and_consequence_class():
    with pytest.raises(ValueError, match="capacity_kn"):
        _screen(_pair(capacity_kn=1300.0), code="api-rp-2sk-2005", analysis="quasi-static")
    with pytest.raises(ValueError, match="consequence_class"):
        _screen(_pair(), code="api-rp-2sk-2005", analysis="quasi-static", consequence_class=1)


def test_consequence_class_is_printed_as_an_integer():
    l1 = _screen(_pair(dynamic_tension_kn=300.0), code="dnv-os-e301-2010",
                 analysis="dynamic", consequence_class=np.int64(2)).lines[0]
    assert "CC2," in l1.basis
    for bad in (1.5, 3, True, np.bool_(True), "2", None):
        with pytest.raises((TypeError, ValueError), match="consequence_class"):
            _screen(_pair(dynamic_tension_kn=300.0), code="dnv-os-e301-2010",
                    analysis="dynamic", consequence_class=bad)


# Input domain: every numeric input is refused when it is not a real, finite number.
BAD_SCALARS = [
    float("nan"), float("inf"), None, True, np.bool_(False), np.timedelta64(5, "s"),
    np.datetime64("2026-12-25"), datetime.timedelta(seconds=5), datetime.datetime(2026, 12, 25),
    1 + 0j, np.ma.masked, np.ma.array(5.0, mask=True), "5000", "",
]


@pytest.mark.parametrize("bad", BAD_SCALARS, ids=repr)
@pytest.mark.parametrize(
    "field", ["length_m", "submerged_weight_kg_per_m", "mbs_kn", "dynamic_tension_kn",
              "capacity_kn"],
)
def test_line_scalar_fields_refuse_non_real_values(field, bad):
    if bad is None and field in ("dynamic_tension_kn", "capacity_kn"):
        pytest.skip("None means not supplied for these optional fields")
    code, extra = "api-rp-2sk-2005", {}
    if field == "capacity_kn":
        code, extra = "dnv-os-e301-2010", {"consequence_class": 2}
    with pytest.raises((TypeError, ValueError), match=field):
        _screen(_pair(**{field: bad}), code=code, analysis="quasi-static", **extra)


@pytest.mark.parametrize("bad", BAD_SCALARS, ids=repr)
@pytest.mark.parametrize("field", ["water_depth_m", "yaw_deg"])
def test_call_scalars_refuse_non_real_values(field, bad):
    with pytest.raises((TypeError, ValueError), match=field):
        _screen(_pair(), code="api-rp-2sk-2005", analysis="quasi-static", **{field: bad})


def _screen_vector(field, value):
    if field == "offset_m":
        return _screen(_pair(), code="api-rp-2sk-2005", analysis="quasi-static", offset_m=value)
    return _screen(_pair(**{field: value}), code="api-rp-2sk-2005", analysis="quasi-static")


@pytest.mark.parametrize("bad", BAD_SCALARS, ids=repr)
@pytest.mark.parametrize("field, size", [("offset_m", 2), ("fairlead_m", 3), ("anchor_m", 3)])
def test_vector_inputs_refuse_non_real_entries(field, size, bad):
    vector = [0.0] * size
    vector[0] = bad
    with pytest.raises((TypeError, ValueError), match=field):
        _screen_vector(field, tuple(vector))


@pytest.mark.parametrize("field, value", [
    ("offset_m", None), ("offset_m", (0.0,)), ("offset_m", (0.0, 0.0, 0.0)), ("offset_m", "00"),
    ("offset_m", np.ma.array([0.0, 0.0], mask=[True, False])), ("fairlead_m", (0.0, 0.0)),
    ("anchor_m", None), ("anchor_m", np.array([1, 0, -1], dtype="timedelta64[s]")),
])
def test_vector_inputs_refuse_wrong_shape_or_type(field, value):
    with pytest.raises((TypeError, ValueError), match=field):
        _screen_vector(field, value)


@pytest.mark.parametrize("field, value", [
    ("condition", " intact"), ("condition", None), ("condition", ["intact"]),
    ("analysis", "Quasi-static"), ("code", b"api-rp-2sk-2005"), ("broken_line", 1),
    ("lines", "L1"), ("lines", [object()]),
])
def test_text_and_container_inputs_refuse_malformed_values(field, value):
    args = dict(code="api-rp-2sk-2005", analysis="quasi-static")
    lines = _pair()
    if field == "lines":
        lines = value
    else:
        args[field] = value
    with pytest.raises((TypeError, ValueError), match=field):
        _screen(lines, **args)


@pytest.mark.parametrize("bad_id", ["", " L1", 1, None])
def test_line_id_refuses_malformed_text(bad_id):
    with pytest.raises((TypeError, ValueError), match="line_id"):
        _screen([_line(line_id=bad_id)], code="api-rp-2sk-2005", analysis="quasi-static")


def test_numpy_integer_inputs_give_the_float_result():
    as_float = _screen(_pair(dynamic_tension_kn=300.0), code="dnv-os-e301-2010",
                       analysis="dynamic", consequence_class=2)
    as_int = mooring_line_utilisation(
        lines=_pair(dynamic_tension_kn=np.int64(300), length_m=np.int32(600),
                    submerged_weight_kg_per_m=np.int64(100), mbs_kn=np.uint32(5000)),
        water_depth_m=np.int64(100), offset_m=np.array([surge_to_400(), 0]),
        yaw_deg=np.int16(0), condition="intact", code="dnv-os-e301-2010",
        analysis="dynamic", consequence_class=np.int8(2),
    )
    assert isclose(as_int.lines[0].utilisation, as_float.lines[0].utilisation, rel_tol=1e-12)
    assert isclose(as_int.lines[0].utilisation, 1397.2 / 5000.0, rel_tol=1e-9)
    assert type(as_int.lines[0].capacity_kn) is float
