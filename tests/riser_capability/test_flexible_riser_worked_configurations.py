import math

import pytest

from digitalmodel.subsea.flexible_pipes.static_configuration import supported_shape
from scripts.riser_capability.build_flexible_riser_worked_configurations import main


def test_wave_balance():
    # H/w=3, bottom span length 4, net buoyant slope -2w over 3.
    # First rise 5-3=2, hog another (5-3)/2=1.
    # At the exit V/w=-2. Fall to sag = 1.5*(sqrt(13)-3).
    r = supported_shape(10, 100, horizontal_n=300, lower_m=4, uplift_n_m=200, buoyed_m=3)
    assert r["hog_m"] == pytest.approx(3)
    assert r["sag_m"] == pytest.approx(3 - 1.5*(math.sqrt(13)-3))
    assert r["radius_m"] == pytest.approx(1.5)
    assert r["top_vertical_n"] == pytest.approx(400-600+100*r["upper_m"])
    assert r["points"][-1][1] == pytest.approx(10)


def test_arch_balance():
    # a=3, lower vertical/w=4 and rise=2. Tarch=500 N both sides.
    r = supported_shape(10, 100, arch_x_m=3*math.asinh(4/3), arch_z_m=2, upper_fraction=0.8)
    assert r["support_tension_n"] == pytest.approx(500)
    assert r["reaction_x_n"] == pytest.approx(-100)
    assert r["reaction_z_n"] == pytest.approx(700)
    assert r["touchdown_n"] == pytest.approx(300)


def test_incomplete_wave_rejected():
    with pytest.raises(ValueError):
        supported_shape(10, 100, horizontal_n=300, lower_m=4, uplift_n_m=200, buoyed_m=1)


def test_committed():
    assert main(["--check"]) == 0
