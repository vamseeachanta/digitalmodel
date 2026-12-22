"""Hand-worked checks of the ASME B31.4 / B31.8 pipeline stress functions."""
import math

import pytest

from digitalmodel.subsea.pipeline import asme_b31_pipeline_stress as A


def test_hoop_stress_forms():
    # 2000 psi, D 12 in, t 0.5 in
    assert A.barlow_hoop_stress(2000.0, 0.0, 12.0, 0.5) == pytest.approx(24000.0)
    assert A.offshore_hoop_stress(2000.0, 0.0, 12.0, 0.5) == pytest.approx(2000 * 11.5 / 1.0)  # D/t < 30 uses D - t
    assert A.offshore_hoop_stress(2000.0, 0.0, 36.0, 1.0) == pytest.approx(36000.0)  # D/t >= 30 thin wall
    assert A.allowable_hoop_stress(65000.0, 0.72) == pytest.approx(46800.0)
    assert A.allowable_hoop_stress(65000.0, 0.72, 0.8, 0.9) == pytest.approx(65000 * 0.72 * 0.8 * 0.9)


def test_required_wall():
    thin = 2000 * 12 / (2 * 30000)
    assert A.wall_for_allowable_hoop_stress(2000.0, 0.0, 12.0, 30000.0, d_over_t=40.0) == pytest.approx(thin)
    assert A.wall_for_allowable_hoop_stress(2000.0, 0.0, 12.0, 30000.0, d_over_t=20.0) == pytest.approx(2000 * 12 / 62000)
    # without d_over_t: thin-wall result gives D/t = 30 -> thin wall used
    assert A.wall_for_allowable_hoop_stress(2000.0, 0.0, 12.0, 30000.0) == pytest.approx(thin)
    with pytest.raises(ValueError):
        A.wall_for_allowable_hoop_stress(0.0, 10.0, 12.0, 30000.0)


def test_longitudinal_and_combined():
    se = A.restrained_thermal_stress(30e6, 6.5e-6, 60.0, 160.0)
    assert se == pytest.approx(-19500.0)
    sl = A.restrained_longitudinal_stress(24000.0, 0.3, se)
    assert sl == pytest.approx(-12300.0)
    z = A.pipe_section_modulus(12.0, 0.5)
    assert z == pytest.approx(math.pi * (12**4 - 11**4) / (32 * 12))
    assert A.restrained_longitudinal_stress(24000.0, 0.3, se, 1000.0 * z, z) == pytest.approx(-11300.0)
    assert A.torsional_shear_stress(1000.0, 50.0) == pytest.approx(10.0)
    assert A.tresca_combined_stress(-12300.0, 24000.0) == pytest.approx(36300.0)
    assert A.tresca_combined_stress(0.0, 0.0, 10.0) == pytest.approx(20.0)
    assert A.von_mises_combined_stress(100.0, 100.0) == pytest.approx(100.0)
    assert A.von_mises_combined_stress(0.0, 0.0, 10.0) == pytest.approx(10 * math.sqrt(3))
    with pytest.raises(ValueError):
        A.restrained_longitudinal_stress(1.0, 0.3, 0.0, 5.0)
