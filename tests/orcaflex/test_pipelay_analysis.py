"""Tests for digitalmodel.orcaflex.pipelay_analysis module."""

import math

import pytest

from digitalmodel.orcaflex.pipelay_analysis import (
    JLayConfig,
    LayOperability,
    PipelayPipeProperties,
    SLayConfig,
    calculate_stinger_radius,
)


class TestPipelayPipeProperties:
    """Tests for pipelay pipe properties."""

    def test_moment_of_inertia_positive(self):
        """Moment of inertia should be positive."""
        pipe = PipelayPipeProperties()
        assert pipe.moment_of_inertia > 0

    def test_bending_stiffness_positive(self):
        """EI should be positive."""
        pipe = PipelayPipeProperties()
        assert pipe.bending_stiffness > 0

    def test_submerged_weight_positive(self):
        """Concrete-coated pipe should sink."""
        pipe = PipelayPipeProperties(coating_thickness=0.06, coating_density=2400.0)
        assert pipe.submerged_weight_per_m > 0


class TestSLayConfig:
    """Tests for S-Lay configuration and analysis."""

    def test_overbend_stress(self):
        """Overbend stress should be proportional to D/R."""
        slay = SLayConfig(stinger_radius=120.0)
        result = slay.calculate_overbend_stress()
        assert result["overbend_bending_strain"] > 0
        assert result["overbend_bending_stress_MPa"] > 0

    def test_min_stinger_radius(self):
        """Minimum stinger radius should satisfy strain limit."""
        slay = SLayConfig(strain_limit_overbend=0.002)
        result = slay.calculate_overbend_stress()
        assert result["min_stinger_radius_m"] > 0
        # If utilisation > 1, stinger radius is too small
        assert result["overbend_strain_utilisation"] > 0

    def test_sagbend_stress(self):
        """Sagbend stress should be computed."""
        slay = SLayConfig(lay_tension=500.0, departure_angle=60.0)
        result = slay.calculate_sagbend_stress()
        assert result["sagbend_radius_m"] > 0
        assert result["sagbend_bending_stress_MPa"] > 0

    def test_departure_angle_table(self):
        """Departure angle table should have multiple entries."""
        slay = SLayConfig(water_depth=200.0)
        table = slay.calculate_departure_angle_table()
        assert len(table) > 0
        for row in table:
            assert "water_depth_m" in row
            assert "departure_angle_deg" in row

    @pytest.mark.xfail(
        strict=True,
        reason="S-lay departure-angle table does not recompute angle with depth",
        raises=AssertionError,
    )
    def test_departure_angle_recomputed_with_depth(self):
        """A depth sweep must recompute the departure angle for each depth."""
        table = SLayConfig(water_depth=200.0).calculate_departure_angle_table()
        assert len({row["water_depth_m"] for row in table}) > 1
        assert len({row["departure_angle_deg"] for row in table}) > 1


class TestJLayConfig:
    """Tests for J-Lay configuration."""

    def test_sagbend_calculation(self):
        """J-Lay sagbend should produce valid results."""
        jlay = JLayConfig(water_depth=1500.0, top_tension=2624.9, tower_angle=3.0)
        result = jlay.calculate_sagbend()
        assert result["sagbend_radius_m"] > 0
        assert result["suspended_length_m"] > 0

    def test_near_vertical_departure(self):
        """J-Lay with small tower angle should have long suspended length."""
        jlay = JLayConfig(water_depth=2000.0, tower_angle=2.0)
        result = jlay.calculate_sagbend()
        assert result["suspended_length_m"] > 2000.0

    def test_deeper_water_longer_span(self):
        """Deeper water should give longer horizontal offset."""
        jlay_deep = JLayConfig(water_depth=2000.0, tower_angle=3.0)
        jlay_shallow = JLayConfig(water_depth=500.0, tower_angle=3.0)
        deep_result = jlay_deep.calculate_sagbend()
        shallow_result = jlay_shallow.calculate_sagbend()
        assert deep_result["horizontal_offset_m"] > shallow_result["horizontal_offset_m"]


class TestLayOperability:
    """Tests for lay rate operability."""

    def test_calm_seas_max_rate(self):
        """Calm seas should give maximum lay rate."""
        op = LayOperability(lay_rate_calm=4.0)
        assert op.lay_rate_at_hs(0.0) == pytest.approx(4.0)

    def test_above_limit_zero_rate(self):
        """Sea state above limit should give zero lay rate."""
        op = LayOperability(max_hs_lay=2.5)
        assert op.lay_rate_at_hs(3.0) == 0.0

    def test_operability_table_format(self):
        """Operability table should have correct structure."""
        op = LayOperability()
        table = op.generate_operability_table()
        assert len(table) > 0
        for row in table:
            assert "hs_m" in row
            assert "lay_rate_km_per_day" in row


class TestStingerRadius:
    """Tests for stinger radius calculation."""

    def test_basic_calculation(self):
        """Min stinger radius should be D/(2*strain)."""
        R = calculate_stinger_radius(pipe_od=0.3, max_overbend_strain=0.002)
        expected = 0.3 / (2 * 0.002)
        assert R == pytest.approx(expected)

    def test_larger_pipe_needs_larger_radius(self):
        """Larger pipe should need larger stinger radius."""
        R_small = calculate_stinger_radius(pipe_od=0.2)
        R_large = calculate_stinger_radius(pipe_od=0.4)
        assert R_large > R_small

    def test_tighter_strain_needs_larger_radius(self):
        """Tighter strain limit should need larger radius."""
        R_loose = calculate_stinger_radius(pipe_od=0.3, max_overbend_strain=0.003)
        R_tight = calculate_stinger_radius(pipe_od=0.3, max_overbend_strain=0.001)
        assert R_tight > R_loose


def _issue_6423_config(**overrides):
    """Issue #6423 case: 60.3 mm bare pipe, 100 km stinger, 10,000 kN tension."""
    pipe = PipelayPipeProperties(
        outer_diameter=0.0603, wall_thickness=0.003015, coating_thickness=0.0
    )
    kwargs = dict(pipe=pipe, water_depth=3000.0, stinger_radius=100000.0,
                  departure_angle=10.0, lay_tension=10000.0)
    kwargs.update(overrides)
    return SLayConfig(**kwargs)


def test_slay_strains_below_rounding_unit_are_not_zero_6423():
    """Hand oracle: overbend 0.0603 / (2 * 100000) = 3.015e-07. Sagbend from
    Archimedes, w = (7850 A_steel - 1025 pi D^2 / 4) g = 13.06 N/m,
    H = 1e7 cos(10 deg), R = H / w = 753,797 m, strain 4.0e-08."""
    cfg = _issue_6423_config()
    over = cfg.calculate_overbend_stress()
    assert over["overbend_bending_strain"] == pytest.approx(3.015e-07, rel=1e-12, abs=0)
    assert over["overbend_bending_stress_MPa"] == pytest.approx(
        207e9 * 3.015e-07 / 1e6, rel=1e-12, abs=0)
    d, t = 0.0603, 0.003015
    steel = math.pi / 4.0 * (d**2 - (d - 2 * t) ** 2)
    w = (7850.0 * steel - 1025.0 * math.pi / 4.0 * d**2) * 9.80665
    assert w == pytest.approx(13.06, abs=0.01)
    h = 1e7 * math.cos(math.radians(10.0))
    sag = cfg.calculate_sagbend_stress()
    assert sag["sagbend_radius_m"] == pytest.approx(h / w, rel=1e-12, abs=0)
    assert sag["horizontal_tension_kN"] == pytest.approx(h / 1000.0, rel=1e-12, abs=0)
    assert sag["sagbend_bending_strain"] == pytest.approx(d * w / (2 * h), rel=1e-12, abs=0)
    assert 3.9e-08 < sag["sagbend_bending_strain"] < 4.1e-08


def test_slay_utilisation_and_radius_agree_with_strain_6423():
    """Default pipe: min stinger radius 0.3238 / (2 * 0.002) = 80.95 m."""
    cfg = SLayConfig()
    over = cfg.calculate_overbend_stress()
    assert over["min_stinger_radius_m"] == pytest.approx(80.95, rel=1e-12, abs=0)
    assert over["overbend_strain_utilisation"] == pytest.approx(
        over["overbend_bending_strain"] / 0.002, rel=1e-12, abs=0)
    sag = cfg.calculate_sagbend_stress()
    assert sag["sagbend_strain_utilisation"] == pytest.approx(
        sag["sagbend_bending_strain"] / 0.002, rel=1e-12, abs=0)


@pytest.mark.parametrize("field,value", [
    ("stinger_radius", float("inf")), ("water_depth", float("-inf")),
    ("lay_tension", float("nan")), ("strain_limit_overbend", None),
    ("departure_angle", "ten"), ("stinger_radius", True),
    ("strain_limit_sagbend", "numpy-bool"),
])
def test_slay_refuses_non_finite_or_non_numeric_inputs_6423(field, value):
    import numpy as np
    if value == "numpy-bool":
        value = np.bool_(True)
    with pytest.raises(ValueError, match=field):
        _issue_6423_config(**{field: value})


def test_slay_refuses_unknown_field_6423():
    with pytest.raises(ValueError, match="stinger_radus"):
        _issue_6423_config(stinger_radus=120.0)


def test_slay_accepts_numpy_numbers_6423():
    import numpy as np
    plain = _issue_6423_config()
    numpy_cfg = _issue_6423_config(stinger_radius=np.int32(100000),
                                   lay_tension=np.int64(10000),
                                   departure_angle=np.float32(10.0))
    assert numpy_cfg.calculate_overbend_stress() == plain.calculate_overbend_stress()
    assert numpy_cfg.calculate_sagbend_stress() == plain.calculate_sagbend_stress()


@pytest.mark.parametrize("limit", [.01, .2])
def test_sagbend_fraction_bound(limit):
    # pipelay/docs/screening-basis.md V2
    with pytest.raises(ValueError, match="strain_limit_sagbend"):
        SLayConfig(lay_tension=200, strain_limit_sagbend=limit)
    result = SLayConfig(lay_tension=200, strain_limit_sagbend=.002).calculate_sagbend_stress()
    assert result["sagbend_strain_utilisation"] == pytest.approx(1.34242, rel=1e-5)


@pytest.mark.parametrize("hs", [-1, True, math.nan, math.inf])
def test_invalid_lay_wave_height(hs):
    with pytest.raises((TypeError, ValueError), match="hs"):
        LayOperability().lay_rate_at_hs(hs)
