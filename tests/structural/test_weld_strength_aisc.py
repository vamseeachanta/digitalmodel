"""Hand-worked checks of the AISC elastic-method weld group functions."""
import pytest

from digitalmodel.structural import weld_strength_aisc as A


def test_flare_bevel_throat_and_strengths():
    # 2 in schedule 40 pipe, OD 2.38 in: R = 1.19 in, 5/16 R = 0.371875 in
    t = A.flare_bevel_groove_throat(1.19)
    assert t == pytest.approx(0.371875)
    assert A.flare_bevel_groove_throat(1.19, "FCAW-S") == pytest.approx(0.371875)
    # gas-shielded processes take 5/8 R = 0.74375 in, not 5/16 R
    assert A.flare_bevel_groove_throat(1.19, "FCAW-G") == pytest.approx(0.74375)
    assert A.flare_bevel_groove_throat(1.19, "GMAW") == pytest.approx(0.74375)
    assert A.flare_bevel_groove_throat(1.19, coefficient=0.5) == pytest.approx(0.595)
    with pytest.raises(ValueError):
        A.flare_bevel_groove_throat(1.19, "SAW")  # not tabulated here: give coefficient
    # small-radius exception: under 3/8 in. (10 mm) no groove throat is credited
    assert A.flare_bevel_groove_throat(0.375, unit="in") == pytest.approx(0.375 * 5 / 16)
    with pytest.raises(ValueError):
        A.flare_bevel_groove_throat(0.30, unit="in")
    with pytest.raises(ValueError):
        A.flare_bevel_groove_throat(9.0, "GMAW", unit="mm")
    # E70: 0.6 * 70 ksi * 0.25 in / 2.00 = 5.25 kip/in
    assert A.weld_metal_allowable_shear_flow(70.0, 0.25) == pytest.approx(5.25)
    assert A.base_metal_allowable_shear_flow(42.0, 0.25, 2.0) == pytest.approx(5.25)


def test_line_group_properties():
    across = A.LineSegments(4.0, 2, 0.0, True)  # two 4 in lines crossing the axis
    parallel = A.LineSegments(4.0, 2, 2.0)  # two 4 in lines 2 in from the axis
    assert A.line_group_length([across, parallel]) == 16.0
    assert A.line_group_inertia([across]) == pytest.approx(2 * 64 / 12)
    assert A.line_group_inertia([parallel]) == pytest.approx(2 * 4 * 4)


def test_shear_flows_and_utilization():
    assert A.direct_shear_flow(300.0, 15.0) == 20.0
    assert A.moment_shear_flow(1200.0, 2.0, 48.0) == 50.0
    assert A.resultant_shear_flow([3.0, 0.0, 0.0], [0.0, 4.0, 0.0]) == pytest.approx(5.0)
    assert A.resultant_shear_flow([1.0, 1.0, 0.0], [2.0, 3.0, 0.0]) == pytest.approx(5.0)
    assert A.utilization(5.0, 10.0) == 0.5


def test_invalid_inputs():
    with pytest.raises(ValueError):
        A.LineSegments(0.0)
    with pytest.raises(ValueError):
        A.resultant_shear_flow([1.0], [1.0, 2.0])
    with pytest.raises(ValueError):
        A.direct_shear_flow(1.0, 0.0)
