import math

import pytest

from digitalmodel.subsea.riser.buoyancy_supported_riser import jumper_load, scr_load
from scripts.riser_capability.build_bsr_worked_configurations import cases, solve, main


def test_catenary_identities():
    # Departure 30 degrees from vertical gives H/T=1/2.
    load, tension = scr_load(100, 10, 30)
    assert tension == pytest.approx(2000)
    assert load.fx_n == pytest.approx(-1000)
    assert load.fz_n == pytest.approx(-1000*math.sqrt(3))
    # From low point to cosh(u)=5/3, sinh(u)=4/3, u=ln(3).
    # a=3 m, giving span 3 ln(3), rise 2, length 4.
    jumper, radius = jumper_load(3*math.log(3), 2, 4, 100)
    assert jumper.fx_n == pytest.approx(300)
    assert jumper.fz_n == pytest.approx(0, abs=1e-8)
    assert radius == pytest.approx(3)
    assert math.hypot(jumper.fx_n, jumper.fz_n+400) == pytest.approx(300+200)


@pytest.mark.parametrize("c", list(cases()), ids=lambda c: str(c["depth_m"]))
def test_tether_polygon(c):
    for removed in (0, 1):
        r = solve(c, removed, 1)
        dx = r["offset_m"]
        h = math.sqrt((c["depth_m"]-c["buoy_depth_m"])**2 - dx**2)
        theta = math.atan2(dx, h)
        tx = r["tension_n"]*math.sin(theta)
        tz = r["tension_n"]*math.cos(theta)
        assert math.hypot(tx-r["sum_fx_n"], tz-c["uplift_n"]-r["sum_fz_n"]) < c["uplift_n"]*1e-9
        assert r["radius_m"] > 0


def test_taut_jumper_rejected():
    with pytest.raises(ValueError):
        jumper_load(3, 4, 5, 100)


def test_committed():
    assert main(["--check"]) == 0
