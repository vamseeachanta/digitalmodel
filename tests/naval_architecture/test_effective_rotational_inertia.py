"""Supplied added rotational inertia composed with point-mass rigid inertia."""

import dataclasses
import math

import pytest

from digitalmodel.naval_architecture.effective_rotational_inertia import (
    AXIS_CONVENTION,
    INPUT_UNVERIFIED_LIMITATION,
    effective_rotational_inertia,
)
from digitalmodel.naval_architecture.gyradius import gyradius_from_point_masses


def _rigid(offset=(0.0, 0.0, 0.0)):
    """Four 1 kg masses at (+-4, +-3, 0) m: Ixx=36, Iyy=64, Izz=100 kg.m2."""
    ox, oy, oz = offset
    return gyradius_from_point_masses(
        [1.0] * 4,
        [(x + ox, y + oy, oz) for x in (-4.0, 4.0) for y in (-3.0, 3.0)],
    )


def _call(rigid=None, **overrides):
    rigid = _rigid() if rigid is None else rigid
    kwargs = dict(
        added_ixx_kg_m2=28.0,
        added_iyy_kg_m2=36.0,
        added_izz_kg_m2=0.0,
        frequency_rad_s=0.5,
        origin_m=getattr(rigid, "centroid_m", None),
        source_id="synthetic-test-coefficients",
    )
    kwargs.update(overrides)
    return effective_rotational_inertia(rigid, **kwargs)


def test_effective_inertia_and_radii_from_independent_values():
    """36+28=64, 64+36=100, 100+0=100 kg.m2; radii sqrt(I/4 kg) = 4, 5, 5 m."""
    result = _call()
    assert result.mass_kg == 4.0
    assert (result.rigid_ixx_kg_m2, result.rigid_iyy_kg_m2, result.rigid_izz_kg_m2) == (
        pytest.approx((36.0, 64.0, 100.0), rel=1e-12)
    )
    assert (result.added_ixx_kg_m2, result.added_iyy_kg_m2, result.added_izz_kg_m2) == (
        28.0, 36.0, 0.0,
    )
    assert (
        result.effective_ixx_kg_m2,
        result.effective_iyy_kg_m2,
        result.effective_izz_kg_m2,
    ) == pytest.approx((64.0, 100.0, 100.0), rel=1e-12)
    assert (
        result.effective_roll_m,
        result.effective_pitch_m,
        result.effective_yaw_m,
    ) == pytest.approx((4.0, 5.0, 5.0), rel=1e-12)


def test_rigid_result_is_retained_unchanged():
    rigid = _rigid()
    result = _call(rigid)
    assert result.rigid is rigid
    assert (rigid.roll, rigid.pitch, rigid.yaw) == pytest.approx((3.0, 4.0, 5.0), rel=1e-12)


def test_zero_added_inertia_reproduces_rigid_radii():
    rigid = _rigid()
    result = _call(rigid, added_ixx_kg_m2=0.0, added_iyy_kg_m2=0, added_izz_kg_m2=0.0)
    assert (result.effective_roll_m, result.effective_pitch_m, result.effective_yaw_m) == (
        rigid.roll, rigid.pitch, rigid.yaw,
    )


def test_metadata_is_retained():
    result = _call(frequency_rad_s=0.0, source_id="  case-A  ")
    assert result.frequency_rad_s == 0.0
    assert result.origin_m == (0.0, 0.0, 0.0)
    assert result.axis_convention == AXIS_CONVENTION
    assert "x longitudinal" in AXIS_CONVENTION
    assert result.source_id == "case-A"
    assert result.limitation == INPUT_UNVERIFIED_LIMITATION
    assert "not verified" in INPUT_UNVERIFIED_LIMITATION


def test_result_is_frozen():
    result = _call()
    with pytest.raises(dataclasses.FrozenInstanceError):
        result.added_ixx_kg_m2 = 0.0


def test_origin_must_match_rigid_centroid():
    rigid = _rigid(offset=(10.0, 0.0, 2.0))
    assert rigid.centroid_m == (10.0, 0.0, 2.0)
    assert _call(rigid, origin_m=[10.0, 0.0, 2.0]).origin_m == (10.0, 0.0, 2.0)
    with pytest.raises(ValueError, match="origin_m"):
        _call(rigid, origin_m=(0.0, 0.0, 0.0))


@pytest.mark.parametrize(
    "origin",
    [(0.0, 0.0), (0.0, 0.0, 0.0, 0.0), (math.nan, 0.0, 0.0), (0.0, math.inf, 0.0),
     ("a", 0.0, 0.0), (True, 0.0, 0.0), None],
)
def test_malformed_origin_raises(origin):
    with pytest.raises(ValueError, match="origin_m"):
        _call(origin_m=origin)


@pytest.mark.parametrize(
    "name", ["added_ixx_kg_m2", "added_iyy_kg_m2", "added_izz_kg_m2"]
)
@pytest.mark.parametrize("value", [-1.0, -1e-300, math.nan, math.inf, -math.inf, True, "1", None])
def test_invalid_added_inertia_raises(name, value):
    with pytest.raises(ValueError, match=name):
        _call(**{name: value})


@pytest.mark.parametrize("value", [-0.1, math.nan, math.inf, True, None])
def test_invalid_frequency_raises(value):
    with pytest.raises(ValueError, match="frequency_rad_s"):
        _call(frequency_rad_s=value)


@pytest.mark.parametrize("value", ["", "   ", None, 7])
def test_invalid_source_id_raises(value):
    with pytest.raises(ValueError, match="source_id"):
        _call(source_id=value)


def test_rigid_input_type_is_checked():
    with pytest.raises(TypeError, match="PointMassGyradiusResult"):
        _call(rigid=object(), origin_m=(0.0, 0.0, 0.0))


def test_effective_inertia_overflow_raises():
    with pytest.raises(ValueError, match="effective inertia"):
        _call(added_ixx_kg_m2=1.7e308, rigid=gyradius_from_point_masses(
            [1.0, 1.0], [(0.0, -9e153, 0.0), (0.0, 9e153, 0.0)]
        ), origin_m=(0.0, 0.0, 0.0))


def test_inputs_are_keyword_only():
    with pytest.raises(TypeError):
        effective_rotational_inertia(_rigid(), 1.0, 1.0, 1.0, 0.5, (0, 0, 0), "s")
