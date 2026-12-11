# ABOUTME: Tests for anchor holding capacity — DNV-RP-E302 / API RP 2SK.
# ABOUTME: Covers drag anchors (soft clay, sand, stiff clay) and suction anchors (clay).
"""Tests for anchor holding capacity — DNV-RP-E302 / API RP 2SK."""
import pytest
import math


@pytest.fixture
def suction_inputs():
    """Synthetic inputs from test_suction_anchor_components_hand_calculation."""
    return dict(
        diameter_m=4.0,
        length_m=6.0,
        su_kpa=10.0,
        alpha=0.5,
        nc=3.0,
        wall_thickness_m=0.5,
    )


@pytest.mark.parametrize("value", [math.nan, math.inf, -math.inf])
@pytest.mark.parametrize(
    "parameter",
    ["anchor_weight_kn", "diameter_m", "length_m", "su_kpa", "alpha", "nc",
     "wall_thickness_m"],
)
def test_anchor_nonfinite_inputs_rejected(parameter, value, suction_inputs):
    """Every physical scalar must be finite, including both capacity factors."""
    from digitalmodel.geotechnical.anchors import (
        drag_anchor_capacity,
        suction_anchor_capacity,
    )

    with pytest.raises(ValueError, match=parameter):
        if parameter == "anchor_weight_kn":
            drag_anchor_capacity(value, "sand", "stevpris")
        else:
            suction_inputs[parameter] = value
            suction_anchor_capacity(**suction_inputs)


@pytest.mark.parametrize("value", [0.0, -1.0])
@pytest.mark.parametrize(
    "parameter", ["anchor_weight_kn", "diameter_m", "length_m", "su_kpa", "alpha", "nc"],
)
def test_anchor_nonpositive_inputs_rejected(parameter, value, suction_inputs):
    """Zero and a synthetic negative unit value bound strictly positive inputs."""
    from digitalmodel.geotechnical.anchors import (
        drag_anchor_capacity,
        suction_anchor_capacity,
    )

    with pytest.raises(ValueError, match=parameter):
        if parameter == "anchor_weight_kn":
            drag_anchor_capacity(value, "sand", "stevpris")
        else:
            suction_inputs[parameter] = value
            suction_anchor_capacity(**suction_inputs)


@pytest.mark.parametrize("wall_thickness_m", [-0.5, 2.0, 2.5])
def test_suction_anchor_geometry_domain(wall_thickness_m, suction_inputs):
    """For synthetic D=4 m, t=-0.5 is negative; t=2 and 2.5 give Di=0 and -1 m."""
    from digitalmodel.geotechnical.anchors import suction_anchor_capacity

    suction_inputs["wall_thickness_m"] = wall_thickness_m
    with pytest.raises(ValueError):
        suction_anchor_capacity(**suction_inputs)


def test_suction_anchor_zero_thickness_limit(suction_inputs):
    """At zero thickness both mechanisms give 240*pi kN for these inputs."""
    from digitalmodel.geotechnical.anchors import suction_anchor_capacity

    suction_inputs["wall_thickness_m"] = 0.0
    result = suction_anchor_capacity(**suction_inputs)
    assert result.plug_uplift_capacity_kn == pytest.approx(240.0 * math.pi)
    assert result.wall_pullout_capacity_kn == pytest.approx(240.0 * math.pi)
    assert result.total_capacity_kn == pytest.approx(240.0 * math.pi)
    assert result.standard == "DNV-RP-E303"


@pytest.mark.parametrize(
    "length, mechanism, friction, bearing, plug, wall",
    [
        (6.0, "plug_uplift", 120.0, 120.0, 240.0, 262.5),
        (3.0, "wall_pullout", 105.0, 52.5, 180.0, 157.5),
    ],
)
def test_suction_anchor_components_hand_calculation(
    suction_inputs, length, mechanism, friction, bearing, plug, wall
):
    """For D=4 and Di=3, friction per metre is 20*pi outside and 15*pi inside.
    Full-base and rim bearing are respectively 120*pi and 52.5*pi kN.
    """
    from digitalmodel.geotechnical.anchors import suction_anchor_capacity

    suction_inputs["length_m"] = length
    result = suction_anchor_capacity(**suction_inputs)
    assert result.governing_mechanism == mechanism
    assert result.plug_uplift_capacity_kn == pytest.approx(plug * math.pi)
    assert result.wall_pullout_capacity_kn == pytest.approx(wall * math.pi)
    assert result.skin_friction_kn == pytest.approx(friction * math.pi)
    assert result.reverse_end_bearing_kn == pytest.approx(bearing * math.pi)
    assert result.total_capacity_kn == pytest.approx((friction + bearing) * math.pi)
    assert result.standard == "DNV-RP-E303"


class TestDragAnchorCapacity:
    def test_holding_capacity_soft_clay(self):
        """Drag anchor in soft clay — capacity depends on anchor weight and soil."""
        from digitalmodel.geotechnical.anchors import drag_anchor_capacity
        result = drag_anchor_capacity(
            anchor_weight_kn=120.0,
            soil_type="soft_clay",
            anchor_type="stevpris",
        )
        assert result.holding_capacity_kn > 0
        assert result.holding_capacity_kn > result.anchor_weight_kn
        assert result.efficiency > 1.0

    def test_holding_capacity_sand(self):
        """Drag anchor in sand — higher efficiency than clay."""
        from digitalmodel.geotechnical.anchors import drag_anchor_capacity
        result_sand = drag_anchor_capacity(
            anchor_weight_kn=120.0,
            soil_type="sand",
            anchor_type="stevpris",
        )
        result_clay = drag_anchor_capacity(
            anchor_weight_kn=120.0,
            soil_type="soft_clay",
            anchor_type="stevpris",
        )
        assert result_sand.efficiency > result_clay.efficiency

    def test_heavier_anchor_more_capacity(self):
        from digitalmodel.geotechnical.anchors import drag_anchor_capacity
        light = drag_anchor_capacity(
            anchor_weight_kn=50.0,
            soil_type="sand",
            anchor_type="stevpris",
        )
        heavy = drag_anchor_capacity(
            anchor_weight_kn=200.0,
            soil_type="sand",
            anchor_type="stevpris",
        )
        assert heavy.holding_capacity_kn > light.holding_capacity_kn

    def test_unknown_soil_raises(self):
        from digitalmodel.geotechnical.anchors import drag_anchor_capacity
        with pytest.raises(ValueError, match="soil"):
            drag_anchor_capacity(
                anchor_weight_kn=100.0,
                soil_type="rock",
                anchor_type="stevpris",
            )

    def test_zero_weight_raises(self):
        from digitalmodel.geotechnical.anchors import drag_anchor_capacity
        with pytest.raises(ValueError):
            drag_anchor_capacity(
                anchor_weight_kn=0.0,
                soil_type="sand",
                anchor_type="stevpris",
            )


class TestSuctionAnchorCapacity:
    def test_suction_anchor_clay(self):
        """Suction anchor in clay — capacity from skin friction + reverse end bearing."""
        from digitalmodel.geotechnical.anchors import suction_anchor_capacity
        result = suction_anchor_capacity(
            diameter_m=5.0,
            length_m=15.0,
            su_kpa=30.0,
            alpha=0.65,
            nc=9.0,
        )
        assert result.total_capacity_kn > 0
        assert result.skin_friction_kn > 0
        assert result.reverse_end_bearing_kn > 0
        assert result.standard == "DNV-RP-E303"

    def test_larger_diameter_more_capacity(self):
        from digitalmodel.geotechnical.anchors import suction_anchor_capacity
        small = suction_anchor_capacity(
            diameter_m=3.0,
            length_m=15.0,
            su_kpa=30.0,
            alpha=0.65,
            nc=9.0,
        )
        large = suction_anchor_capacity(
            diameter_m=6.0,
            length_m=15.0,
            su_kpa=30.0,
            alpha=0.65,
            nc=9.0,
        )
        assert large.total_capacity_kn > small.total_capacity_kn

    def test_zero_length_raises(self):
        from digitalmodel.geotechnical.anchors import suction_anchor_capacity
        with pytest.raises(ValueError):
            suction_anchor_capacity(
                diameter_m=5.0,
                length_m=0.0,
                su_kpa=30.0,
                alpha=0.65,
                nc=9.0,
            )
