"""Three-segment friction, spring calibration and material regressions from the DYNMOOR audit (#4278 items 32, 36, 40)."""

from dataclasses import replace

import pytest

from digitalmodel.dynmoor_mooring.workflow import _line_type
from digitalmodel.subsea.mooring_analysis.dynmoor import (
    DynmoorSegment,
    NonlinearSpring,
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


@pytest.mark.parametrize("percent", [0, 2, 100])
def test_three_segment_grounded_friction(percent):
    line = _three_segments(1, percent)
    table = build_line_table(line)
    row = 10
    h, grounded = table.h[row], table.z[row]
    assert h == pytest.approx(41.6493, abs=0.0001)
    assert grounded == pytest.approx(164.612, abs=0.001)
    # Equal wet weights and EA give one linear tension gradient across the joint.
    gradient = percent / 100 * line.segment1.weight_water_lb_ft
    pull = max(0, h - gradient * grounded)
    assert table.ha[row] == pytest.approx(pull)
    loaded_bed = min(grounded, h / gradient) if gradient else grounded
    extension = ((300 - grounded) * h + loaded_bed * (h + pull) / 2) / line.segment1.ea_lb
    rigid = replace(line.segment1, modulus_ksi=0)  # existing inextensible convention
    rigid_table = build_line_table(replace(line, segment1=rigid, segment2=rigid, segment3=rigid))
    assert table.u[row] - rigid_table.u[row] == pytest.approx(extension)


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
