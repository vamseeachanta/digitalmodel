"""Hand-worked checks of the API RP 2RD / STD 2RD pipe stress terms."""
import math

import pytest

from digitalmodel.drilling_riser.postprocess.pressure import collapse_pressure_mpa
from digitalmodel.riser import api_2rd_pipe_checks as R


def test_principal_stresses_and_von_mises():
    # D 0.3, t 0.02, Di 0.26; p_i 20 MPa, p_o 10 MPa
    assert R.radial_stress(20.0, 10.0, 0.3, 0.26) == pytest.approx(-(3.0 + 5.2) / 0.56)
    assert R.hoop_stress(20.0, 10.0, 0.3, 0.02) == pytest.approx(10 * 0.3 / 0.04 - 20)
    assert R.true_wall_tension(1000.0, 20.0, 2.0, 10.0, 3.0) == pytest.approx(1010.0)
    s_up = R.axial_stress(100.0, 2.0, 10.0, 0.5, 0.3, 0.02, 1)
    s_dn = R.axial_stress(100.0, 2.0, 10.0, 0.5, 0.3, 0.02, -1)
    assert (s_up, s_dn) == pytest.approx((50 + 2.8, 50 - 2.8))
    assert R.von_mises_from_principal(100.0, 0.0, 0.0) == pytest.approx(100.0)
    assert R.von_mises_from_principal(100.0, -100.0, 0.0) == pytest.approx(100 * math.sqrt(3))
    assert R.basic_allowable_stress(450.0) == pytest.approx(300.0)
    assert R.basic_allowable_stress(450.0, 1.5) == pytest.approx(450.0)
    # #5743 review: the errata were issued June 10, 2009 for the June 1998 first edition.
    assert "June 10, 2009" in R.__doc__ and "1998 errata" not in R.__doc__


def test_collapse_terms_agree_with_main_combined_value():
    d, t, s, e = 0.3, 0.02, 450.0, 207000.0
    py = R.yield_collapse_pressure(d, t, s)
    pel = R.elastic_collapse_pressure(d, t, e)
    assert py == pytest.approx(60.0)
    assert pel == pytest.approx(2 * e * (t / d) ** 3 / 0.91)
    assert R.combined_collapse_pressure(py, pel) == pytest.approx(collapse_pressure_mpa(d, t, s, e), rel=1e-12)
    assert R.plastic_collapse_pressure(d, t, s, 0.85) == pytest.approx(51.0)


def test_capacities():
    d, t, s = 0.3, 0.02, 450.0
    assert R.pipe_wall_area(d, t) == pytest.approx(math.pi * 0.28 * 0.02)
    assert R.yield_tension(d, t, s) == pytest.approx(450 * math.pi * 0.0056)
    my = R.yield_moment(d, t, s)
    assert my == pytest.approx(math.pi / 4 * 450 * 0.28**2 * 0.02)
    assert R.plastic_moment(d, t, s) == pytest.approx(450 * 0.28**2 * 0.02)
    with pytest.raises(ValueError):
        R.axial_stress(1.0, 1.0, 1.0, 1.0, 0.3, 0.02, 0)
    with pytest.raises(ValueError):
        R.hoop_stress(1.0, 0.0, 0.3, 0.2)


def test_fabrication_fraction():
    with pytest.raises(ValueError, match="fabrication_factor"):
        R.plastic_collapse_pressure(300, 15, 400, 85)
    assert R.plastic_collapse_pressure(300, 15, 400, 0.85) == pytest.approx(34)
