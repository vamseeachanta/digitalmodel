"""Three-segment friction, spring calibration and material regressions from the DYNMOOR audit (#4278 items 32, 36, 40)."""

from dataclasses import replace
from math import hypot

import pytest

from digitalmodel.dynmoor_mooring.workflow import _line_type
from digitalmodel.subsea.mooring_analysis.dynmoor import (
    DynmoorLineType,
    DynmoorSegment,
    NonlinearSpring,
    _spring_constants,
    _spring_stretch,
    _sub,
    build_line_table,
)


def _three_segments(strength_kips, friction_percent=0):
    segment = dict(material="none", length_ft=100, weight_air_lb_ft=1,
                   area_in2=1, modulus_ksi=10, breaking_strength_kips=strength_kips)
    return _line_type({
        "segments": [segment] * 3,
        "vertical_distance_anchor_to_fairlead_ft": 100,
        "bottom_friction_percent": friction_percent,
    }, 0)


@pytest.mark.parametrize(
    ("percent", "pull_lb", "extension_ft"),
    [(0, 41.649313, 1.249479), (2, 38.357075, 1.222382), (100, 0, 0.650615)],
)
def test_three_segment_grounded_friction(percent, pull_lb, extension_ft):
    line = _three_segments(1, percent)
    table = build_line_table(line)
    row = 10
    assert table.h[row] == pytest.approx(41.6493, abs=0.0001)
    assert table.z[row] == pytest.approx(164.612, abs=0.001)
    # Independent audit values pin the pull and integrated extension.
    assert table.ha[row] == pytest.approx(pull_lb, rel=1e-6, abs=0.0)
    rigid = replace(line.segment1, modulus_ksi=0)  # existing inextensible convention
    rigid_table = build_line_table(replace(line, segment1=rigid, segment2=rigid, segment3=rigid))
    assert table.u[row] - rigid_table.u[row] == pytest.approx(extension_ft, rel=1e-6)


@pytest.mark.parametrize(
    ("load_lb", "grounded_ft", "extension_ft", "pull_lb"),
    [
        (20, 40, 0.3168, 18.4),  # short bed: endpoint tensions 20 and 18.4 lb
        (1, 40, 0.01325, 0),  # only 25 ft of the first segment slides
        (20, 140, 0.256, 12),  # joint tension 16 lb; anchor tension 12 lb
        (5, 140, 0.02725, 0),  # joint tension 1 lb; 25 ft slides past the joint
        (2, 140, 0.009, 0),  # only 20 ft of the second segment slides
    ],
)
def test_grounded_friction_unequal_segments(load_lb, grounded_ft, extension_ft, pull_lb):
    # Segment lengths 100/80/60 ft; wet weights 2/5 lb/ft; mu = 0.02.
    # EA = 10,000/20,000/30,000 lb. Sum trapezoidal tension areas / EA.
    extension, pull = _sub(100, 80, 60, 0.04, 0.1, 10000, 20000, 30000,
                           load_lb, grounded_ft)
    assert extension == pytest.approx(extension_ft)
    assert pull == pytest.approx(pull_lb)


def test_three_segment_unequal_weights_short_grounded_length():
    line = _three_segments(0.02, 2)
    # At H = 20 lb, suspend 60/80/60 ft of wet weights 2/5/3 lb/ft.
    # Vertical tensions at the joints are 120, 520 and 700 lb.
    depth = ((hypot(20, 120) - 20) / 2
             + (hypot(20, 520) - hypot(20, 120)) / 5
             + (hypot(20, 700) - hypot(20, 520)) / 3)
    line = replace(
        line,
        segment1=replace(line.segment1, weight_air_lb_ft=2),
        segment2=replace(line.segment2, length_ft=80, weight_air_lb_ft=5, modulus_ksi=20),
        segment3=replace(line.segment3, length_ft=60, weight_air_lb_ft=3, modulus_ksi=30),
        water_depth_ft=depth,
    )
    table = build_line_table(line)
    assert table.h[-1] == 20
    # CATNRY retains its legacy Newton acceptance; exact SUB values are pinned above.
    assert table.z[-1] == pytest.approx(40, abs=0.02)
    assert table.z[-1] < line.segment1.length_ft
    assert table.ha[-1] == pytest.approx(18.4, abs=0.001)
    rigid = replace(line, **{
        name: replace(getattr(line, name), modulus_ksi=0)
        for name in ("segment1", "segment2", "segment3")
    })
    assert table.u[-1] - build_line_table(rigid).u[-1] == pytest.approx(0.3168, abs=0.00001)


@pytest.mark.parametrize(("load_lb", "strain_percent"), [(750, 10.5), (1000, 21)])
def test_spring_calibration_at_fitted_peak(load_lb, strain_percent):
    spring = NonlinearSpring(length_ft=100, breaking_strength_kips=1,
                             ep1=10.5, p1=75, ep2=21, p2=100)
    constants = _spring_constants(spring)
    assert _spring_stretch(load_lb, *constants) == pytest.approx(strain_percent)
    line = DynmoorLineType(
        segment1=DynmoorSegment("none", 300, 1, 1, 0, load_lb / 1000),
        water_depth_ft=100,
    )
    bare = build_line_table(line)
    fitted = build_line_table(replace(line, spring=spring))
    assert fitted.h[-1] == load_lb
    assert fitted.u[-1] - bare.u[-1] == pytest.approx(strain_percent)


def test_spring_load_above_fitted_peak_has_named_error():
    spring = NonlinearSpring(length_ft=100, breaking_strength_kips=1,
                             ep1=10.5, p1=75, ep2=21, p2=100)
    with pytest.raises(ValueError, match=r"load 100.1.*fitted maximum 100.*%"):
        _spring_stretch(1001, *_spring_constants(spring))


def test_spring_negative_linear_term_is_rejected():
    spring = NonlinearSpring(length_ft=100, breaking_strength_kips=1,
                             ep1=1, p1=10, ep2=2, p2=50)
    with pytest.raises(ValueError, match="negative linear term"):
        _spring_constants(spring)


def test_spring_calibration_on_decreasing_branch_is_rejected():
    # p = -20.833 e**2 + 95.833 e peaks at 2.3%, so the 3% point is never returned.
    spring = NonlinearSpring(length_ft=100, breaking_strength_kips=1,
                             ep1=1, p1=75, ep2=3, p2=100)
    with pytest.raises(ValueError, match=r"3% stretch lies beyond .* 2.3%"):
        _spring_constants(spring)


def test_purely_quadratic_spring_calibration_is_accepted():
    # 90 / 10 = (3.3 / 1.1)**2, so the exact linear term is zero.
    spring = NonlinearSpring(length_ft=100, breaking_strength_kips=1,
                             ep1=1.1, p1=10, ep2=3.3, p2=90)
    constants = _spring_constants(spring)
    assert constants[1] == 0.0
    assert _spring_stretch(100, *constants) == pytest.approx(1.1)
    assert _spring_stretch(900, *constants) == pytest.approx(3.3)


def test_anchor_table_adds_segment_and_spring_stretch():
    # EA = 10 kips, 300 ft segment at 100 lb: 3 ft; spring at 10% load: 1% of 100 ft.
    spring = NonlinearSpring(length_ft=100, breaking_strength_kips=1,
                             ep1=1, p1=10, ep2=2, p2=24)
    line = DynmoorLineType(segment1=DynmoorSegment("none", 300, 0.2, 1, 10, 0.1),
                           water_depth_ft=100)
    rigid = replace(line, segment1=replace(line.segment1, modulus_ksi=0))
    assert build_line_table(line).u[-1] - build_line_table(rigid).u[-1] == pytest.approx(3)
    both = build_line_table(replace(line, spring=spring))
    assert both.u[-1] - build_line_table(rigid).u[-1] == pytest.approx(4)


@pytest.mark.parametrize("percent", [-2, float("nan"), float("inf"), -float("inf")])
@pytest.mark.parametrize("source", ["workflow", "direct"])
def test_invalid_bottom_friction_is_rejected(percent, source):
    with pytest.raises(ValueError, match="bottom_friction_percent must be finite and nonnegative"):
        if source == "workflow":
            _three_segments(1, percent)
        else:
            DynmoorLineType(segment1=DynmoorSegment(), bottom_friction_percent=percent)


@pytest.mark.parametrize(("load", "strain_percent"), [(100, 1), (240, 2)])
def test_three_segment_spring_calibration(load, strain_percent):
    # The segment strength selects the final table load independently of the spring.
    line = _three_segments(load / 1000)
    spring = NonlinearSpring(length_ft=100, breaking_strength_kips=1, ep1=1, p1=10, ep2=2, p2=24)
    bare = build_line_table(line)
    fitted = build_line_table(replace(line, spring=spring))
    assert bare.h[-1] == fitted.h[-1] == load
    strain = 100 * (fitted.u[-1] - bare.u[-1]) / spring.length_ft
    assert strain == pytest.approx(strain_percent)


@pytest.mark.parametrize("material", ["chian", None])
@pytest.mark.parametrize("source", ["workflow", "segment"])
def test_active_material_wet_weight(material, source):
    def wet_weight(name):
        if source == "segment":
            return DynmoorSegment(name, 100, 100).weight_water_lb_ft
        line = _line_type({
            "segments": [dict(material=name, length_ft=100, weight_air_lb_ft=100)],
            "vertical_distance_anchor_to_fairlead_ft": 100,
        }, 0)
        return line.segment1.weight_water_lb_ft

    assert wet_weight("chain") == 87
    assert wet_weight("none") == 100
    with pytest.raises(ValueError, match=str(material)):
        wet_weight(material)


def test_inactive_third_segment_needs_no_wet_weight():
    line = _three_segments(1)
    blank = DynmoorSegment()
    expected = build_line_table(replace(line, segment3=blank))
    unused = replace(blank, material="unused")
    assert build_line_table(replace(line, segment3=unused)) == expected


def test_short_active_third_segment_requires_known_material():
    line = _three_segments(1)
    short = replace(line.segment3, length_ft=1, material="chian")
    with pytest.raises(ValueError, match="chian"):
        build_line_table(replace(line, segment3=short))
