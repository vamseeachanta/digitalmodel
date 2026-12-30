"""Hand-worked checks of the AISC elastic-method weld group functions."""
import numpy as np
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


@pytest.mark.parametrize("function, args", [
    (A.LineSegments, (4, 1.5)), (A.LineSegments, (4, True)),
    (A.LineSegments, (4, 1, True)), (A.LineSegments, (4, 1, 1, "false")),
    (A.line_group_length, ([],)), (A.line_group_inertia, ([],)),
    (A.line_group_length, (None,)), (A.line_group_length, ([None],)),
    (A.flare_bevel_groove_throat, (1, None)),
    (A.weld_metal_allowable_shear_flow, (70, 0.25, True)),
    (A.base_metal_allowable_shear_flow, (42, 0.25, True)),
    (A.direct_shear_flow, (False, 15)), (A.moment_shear_flow, (1200, False, 48)),
    (A.resultant_shear_flow, ([], [])), (A.resultant_shear_flow, (None, [])),
    (A.resultant_shear_flow, ([False, 0, 0], [0, 0, 0])),
    (A.utilization, (-12, 10)), (A.utilization, (False, 10)),
    (A.utilization, (float("nan"), 10)),
])
def test_invalid_strength_inputs(function, args):
    with pytest.raises(ValueError):
        function(*args)


def test_integer_shear_flow_products():
    # Own inertia L³/12, Mc/I, vector magnitude and base strength F t / Omega.
    length = np.int16(200)
    assert A.line_group_inertia([A.LineSegments(length, across=True)]) == pytest.approx(200**3 / 12)
    assert A.moment_shear_flow(np.int16(1000), np.int16(100), 1000) == 100
    assert A.resultant_shear_flow([length, 0], [0, 0]) == 200
    assert A.base_metal_allowable_shear_flow(np.int16(500), np.int16(100), 2) == 25000


@pytest.mark.parametrize("direct, moment", [
    ({0: 30, 1: 0}, {0: 0, 1: 40}),
    ({0, 30}, {0, 40}),
    (b"30", b"40"),
    ([0, 0, 0, 30], [0, 0, 0, 0]),
])
def test_shear_flow_requires_ordered_spatial_components(direct, moment):
    # Orthogonal components give sqrt(30² + 40²) = 50 N/mm.
    assert A.resultant_shear_flow(np.array([30, 0]), [0, 40]) == 50
    with pytest.raises(ValueError, match="direct|moment"):
        A.resultant_shear_flow(direct, moment)


def test_flare_bevel_rejects_empty_unit_list():
    # AISC 360-10 Table J2.2, SMAW at the 10 mm radius limit.
    assert A.flare_bevel_groove_throat(10, unit="mm") == 3.125
    with pytest.raises(ValueError, match="unit"):
        A.flare_bevel_groove_throat(10, unit=[])


@pytest.mark.parametrize("strength, stress", [
    (A.weld_metal_allowable_shear_flow, 70),
    (A.base_metal_allowable_shear_flow, 42),
])
def test_asd_factor_cannot_amplify_nominal_strength(strength, stress):
    # AISC 360-10 J2.4. Both nominal flows are 42 ksi × 0.250 in = 10.5 kip/in.
    assert strength(stress, 0.25, 2) == 5.25
    with pytest.raises(ValueError, match="omega"):
        strength(stress, 0.25, 0.5)
