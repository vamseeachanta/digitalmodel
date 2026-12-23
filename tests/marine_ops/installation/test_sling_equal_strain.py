"""Hand-worked checks of the equal-strain sling length adjustment."""
import math

import pytest

from digitalmodel.marine_ops.installation import sling_equal_strain as S


def test_geometry():
    assert S.sling_length_from_offsets(3.0, 4.0, 12.0) == pytest.approx(13.0)
    assert S.sling_length((0.0, 0.0, 10.0), (3.0, 4.0, -2.0)) == pytest.approx(13.0)
    assert S.vertical_direction_cosine(12.0, 13.0) == pytest.approx(12 / 13)
    assert S.stretched_sling_length(3.0, 4.0, 12.0, 0.5) == pytest.approx(math.sqrt(9 + 16 + 12.5**2))


def test_equal_tension_and_stretch():
    # one vertical sling and two at cos = 0.8: T = W / 2.6
    assert S.equal_sling_tension(2600.0, [1.0, 0.8, 0.8]) == pytest.approx(1000.0)
    assert S.vertical_sling_stretch(1000.0, 50.0, 500000.0) == pytest.approx(0.1)


def test_shortening_gives_reference_strain():
    v, z = 50.0, 0.1
    length = S.sling_length_from_offsets(30.0, 0.0, 40.0)  # 50 m inclined sling ... vertical drop 40
    stretched = S.stretched_sling_length(30.0, 0.0, 40.0, z)
    b = S.equal_strain_shortening(length, stretched, v, z)
    assert S.shortened_sling_strain(length, stretched, b) == pytest.approx(z / v)
    # the vertical reference sling itself needs no shortening
    assert S.equal_strain_shortening(v, v + z, v, z) == pytest.approx(0.0, abs=1e-12)


def test_reference_lengthening_and_tension():
    zp = S.reference_lengthening_stretch(50.0, 0.1, 80.0, 0.08)
    assert zp == pytest.approx(50.1 / (80 / 0.08 + 1))
    assert S.reference_lengthening_for_equal_strain(50.0, 0.1, 80.0, 0.08) == pytest.approx(0.1 - zp)
    assert S.sling_tension_from_stretch(500000.0, 50.0, 0.1) == pytest.approx(1000.0)
    assert S.sling_strain(0.1, 50.0) == pytest.approx(0.002)
    with pytest.raises(ValueError):
        S.equal_sling_tension(1.0, [])
