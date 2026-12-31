"""Sand friction and end bearing limits, API RP 2GEO (2011) Sec. 8.1.2 to 8.1.4, Table 1."""

import math

import pytest

from digitalmodel.geotechnical.piles import (
    SandDesignParameters,
    axial_capacity,
    end_bearing_sand,
    sand_design_parameters,
    skin_friction_sand,
)


@pytest.mark.parametrize(
    "density, soil, beta, f_limit, nq, q_limit",
    [
        ("medium dense", "sand-silt", 0.29, 67, 12, 3000),
        ("medium dense", "sand", 0.37, 81, 20, 5000),
        ("dense", "sand-silt", 0.37, 81, 20, 5000),
        ("dense", "sand", 0.46, 96, 40, 10000),
        ("very dense", "sand-silt", 0.46, 96, 40, 10000),
        ("Very Dense", "Sand", 0.56, 115, 50, 12000),
    ],
)
def test_table_1_values_and_limits(density, soil, beta, f_limit, nq, q_limit):
    p = sand_design_parameters(density, soil)
    low = skin_friction_sand(100.0, p)
    assert (low.unit_friction_kpa, low.limited) == (pytest.approx(100 * beta), False)
    high = skin_friction_sand(1000.0, p)
    assert (high.unit_friction_kpa, high.limited) == (f_limit, True)
    assert end_bearing_sand(100.0, p).unit_bearing_kpa == pytest.approx(100 * nq)
    tip = end_bearing_sand(1000.0, p)
    assert (tip.unit_bearing_kpa, tip.limited) == (q_limit, True)
    assert "Table 1" in p.source


@pytest.mark.parametrize(
    "density, soil",
    [("very loose", "sand"), ("loose", "sand"), ("loose", "sand-silt"),
     ("medium dense", "silt"), ("dense", "silt"), ("dense", "carbonate sand")],
)
def test_soils_marked_not_applicable_are_refused(density, soil):
    with pytest.raises(ValueError, match="CPT-based"):
        sand_design_parameters(density, soil)


def clay_over_sand(penetration_m, *, sublayer_m=1.0):
    """Issue #5168: 40 m of clay (su = 10 + 2 z, gamma' 8) over dense sand (gamma' 10)."""
    layers = []
    for i in range(round(penetration_m / sublayer_m)):
        z = (i + 0.5) * sublayer_m
        if z < 40:
            layers.append({"type": "clay", "thickness_m": sublayer_m, "su_kpa": 10 + 2 * z,
                           "sigma_v_kpa": 8 * z})
        else:
            layers.append({"type": "sand", "thickness_m": sublayer_m, "relative_density": "dense",
                           "sigma_v_kpa": 320 + 10 * (z - 40)})
    layers[-1]["sigma_v_kpa"] = 320 + 10 * (penetration_m - 40)
    return layers


@pytest.mark.parametrize(
    "penetration_m, capacity_mn, tip_condition",
    [(50, 36.7, "unplugged"), (60, 48.4, "unplugged"), (70, 60.2, "unplugged"),
     (80, 66.7, "plugged"), (90, 72.8, "plugged")],
)
def test_clay_over_dense_sand_case(penetration_m, capacity_mn, tip_condition):
    result = axial_capacity(2.0, penetration_m, clay_over_sand(penetration_m), wall_thickness_m=0.050)
    assert result.total_capacity_kn / 1000 == pytest.approx(capacity_mn, rel=0.01)
    assert result.tip_condition == tip_condition


def test_80_m_case_by_hand():
    # Sand from 40 to 80 m: 0.46 x 320 = 147 kPa > 96, so f = 96 kPa throughout:
    # pi x 2 x 40 x 96 = 24,127 kN. Tip: 40 x 720 = 28.8 MPa > 10, so q A = 10,000 pi = 31,416 kN.
    result = axial_capacity(2.0, 80.0, clay_over_sand(80), tip_condition="closed")
    assert result.end_bearing_kn == pytest.approx(31416, abs=1)
    clay = axial_capacity(2.0, 40.0, clay_over_sand(80)[:40], tip_condition="closed")
    assert result.skin_friction_kn - clay.skin_friction_kn == pytest.approx(24127, abs=1)
    assert result.tip_condition == "closed (stated by the caller)"
    assert result.sand_sources == ["API RP 2GEO (2011) Sec. 8.1.4, Table 1, dense sand"]


def test_50_m_case_is_unplugged_and_needs_the_wall():
    # Issue #5201, wall 50 mm. Tip: 40 x 420 = 16.8 MPa > 10, so plugged 10,000 pi = 31,416 kN.
    # Sand 40 to 50 m: 0.46 x 320 = 147 > 96 kPa: pi x 2 x 10 x 96 = 6,031.9 kN.
    # Clay: f = alpha su, alpha = 0.5 (su/8z)^-0.5 or 0.5 (su/8z)^-0.25, 1 m layers: 11,199 kN.
    # Qf = 17,231 kN. Unplugged: 31,416 x (1 - 0.95^2) + 0.95 x 17,231 = 3,063 + 16,369 = 19,432 kN.
    layers = clay_over_sand(50)
    with pytest.raises(ValueError, match="not taken as plugged by default"):
        axial_capacity(2.0, 50.0, layers)
    with pytest.raises(ValueError, match="give wall_thickness_m"):
        axial_capacity(2.0, 50.0, layers, wall_thickness_m=0.05, tip_condition="closed")
    result = axial_capacity(2.0, 50.0, layers, wall_thickness_m=0.050)
    assert result.tip_condition == "unplugged"
    assert result.skin_friction_kn == pytest.approx(17231, abs=10)
    assert result.end_bearing_kn == pytest.approx(19432, abs=10)
    assert result.total_capacity_kn == pytest.approx(36660, abs=10)
    closed = axial_capacity(2.0, 50.0, layers, tip_condition="closed")
    assert closed.total_capacity_kn == pytest.approx(48650, abs=10)  # 1.33 times


def test_short_wide_pile_is_unplugged():
    # D 4 m, wall 50 mm, 10 m of dense sand at sigma'v = 100 kPa: f = 46 kPa, q = 4000 kPa.
    # Plugged: 4000 x pi x 4 = 50,265 kN. Unplugged: annulus pi/4 (16 - 15.21) = 0.620465 m2
    # x 4000 = 2481.9 kN, plus inner friction pi x 3.9 x 10 x 46 = 5636.0 kN.
    layers = [{"type": "sand", "thickness_m": 10.0, "relative_density": "dense", "sigma_v_kpa": 100.0}]
    result = axial_capacity(4.0, 10.0, layers, wall_thickness_m=0.050)
    assert result.tip_condition == "unplugged"
    assert result.end_bearing_kn == pytest.approx(8117.9, abs=0.5)
    assert result.skin_friction_kn == pytest.approx(math.pi * 4 * 10 * 46)


def test_caller_supplied_parameters_need_all_four_and_a_source():
    layer = {"type": "sand", "thickness_m": 10.0, "sigma_v_kpa": 100.0}
    own = dict(beta=0.30, limiting_friction_kpa=25.0, nq=10.0, limiting_bearing_kpa=800.0,
               source="site CPT report")
    result = axial_capacity(1.0, 10.0, [{**layer, "sand_parameters": own}], tip_condition="closed")
    assert result.skin_friction_kn == pytest.approx(math.pi * 10 * 25)
    assert result.end_bearing_kn == pytest.approx(800 * math.pi / 4)
    assert result.sand_sources == ["site CPT report"]
    # #7103 F8 after-merge read: a numbered ValueError, no longer a bare TypeError.
    with pytest.raises(ValueError, match=r"layer 1 \(sand\): sand_parameters needs exactly"):
        axial_capacity(1.0, 10.0, [{**layer, "sand_parameters": {"beta": 0.3, "source": "x"}}],
                       tip_condition="closed")
    with pytest.raises(ValueError, match="source"):
        SandDesignParameters(0.3, 25.0, 10.0, 800.0, source=" ")
    with pytest.raises(ValueError, match="nq"):
        SandDesignParameters(0.3, 25.0, float("nan"), 800.0, source="x")


@pytest.mark.parametrize(
    "extra, message",
    [
        ({}, "either relative_density or sand_parameters"),
        ({"phi_deg": 35.0, "k0": 0.8}, "no longer used"),
        ({"relative_density": "dense", "nq": 40.0}, "no longer used"),
    ],
)
def test_sand_layer_without_table_parameters_is_refused(extra, message):
    layer = {"type": "sand", "thickness_m": 10.0, "sigma_v_kpa": 100.0, **extra}
    with pytest.raises(ValueError, match=message):
        axial_capacity(1.0, 10.0, [layer])


def test_geometry_is_checked():
    layer = {"type": "sand", "thickness_m": 10.0, "relative_density": "dense", "sigma_v_kpa": 100.0}
    with pytest.raises(ValueError, match="add up to 10 m"):
        axial_capacity(1.0, 20.0, [layer])
    with pytest.raises(ValueError, match="wall_thickness_m"):
        axial_capacity(1.0, 10.0, [layer], wall_thickness_m=0.5)
