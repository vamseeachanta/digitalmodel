"""Per-line tension utilisation at a prescribed offset (aceengineer-website#545).

Comparators use ``math`` only: the grounded catenary closed form
(Cable Structures (1981): X = L - s + x) and the code limits as numbers
(API RP 2SK (2005) §7.2 Table 5; DNV-OS-E301 (2010-10) Ch.2 Sec.2 Tables D1/D2
and C203; DNV-OS-E301 (2021-07) Ch.2 Sec.2 Tables 1/2).
"""

from math import acosh, hypot, isclose, sqrt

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
    args = dict(lines=two_lines(), water_depth_m=DEPTH, offset_m=(0.0, 0.0),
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
