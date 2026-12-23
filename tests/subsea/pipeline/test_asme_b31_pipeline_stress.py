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
    # thin-wall result gives D/t = 30 exactly: thin wall governs and gives 30,000 psi
    t = A.wall_for_allowable_hoop_stress(2000.0, 0.0, 12.0, 30000.0)
    assert t == pytest.approx(thin)
    assert A.offshore_hoop_stress(2000.0, 0.0, 12.0, t) == pytest.approx(30000.0)
    # D - t side: 2000 psi, 12 in, 20,000 psi -> t = 24000 / 42000, D/t = 21
    t = A.wall_for_allowable_hoop_stress(2000.0, 0.0, 12.0, 20000.0)
    assert t == pytest.approx(24000 / 42000)
    assert 12.0 / t < 30.0
    assert A.offshore_hoop_stress(2000.0, 0.0, 12.0, t) == pytest.approx(20000.0)
    # thin side: 40,000 psi -> t = 0.3, D/t = 40
    t = A.wall_for_allowable_hoop_stress(2000.0, 0.0, 12.0, 40000.0)
    assert t == pytest.approx(0.3)
    assert A.offshore_hoop_stress(2000.0, 0.0, 12.0, t) == pytest.approx(40000.0)
    with pytest.raises(ValueError):
        A.wall_for_allowable_hoop_stress(0.0, 10.0, 12.0, 30000.0)


def test_required_wall_inside_the_d_over_t_jump():
    # 29,500 psi lies between 14.5 dP = 29,000 and 15 dP = 30,000 psi. The old
    # D - t inverse gave 0.393443 in, D/t = 30.5, and 30,500 psi on the forward check.
    t = A.wall_for_allowable_hoop_stress(2000.0, 0.0, 12.0, 29500.0)
    assert t > 12.0 / 30.0
    assert A.offshore_hoop_stress(2000.0, 0.0, 12.0, t) <= 29500.0
    assert A.offshore_hoop_stress(2000.0, 0.0, 12.0, 0.393443) == pytest.approx(30500.0, rel=1e-5)


@pytest.mark.parametrize("allowable", [5000.0, 14000.0, 28000.0, 28999.0, 29000.0, 29001.0,
                                       29500.0, 29999.0, 30000.0, 30001.0, 45000.0, 80000.0])
def test_required_wall_passes_forward_check_both_sides_of_30(allowable):
    t = A.wall_for_allowable_hoop_stress(2000.0, 0.0, 12.0, allowable)
    assert A.offshore_hoop_stress(2000.0, 0.0, 12.0, t) <= allowable * (1 + 1e-12)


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
    # equal biaxial tension: the zero radial principal governs
    assert A.tresca_combined_stress(100.0, 100.0) == pytest.approx(100.0)
    assert A.tresca_combined_stress(100.0, 100.0, in_plane_only=True) == pytest.approx(0.0)
    assert A.tresca_combined_stress(50.0, 100.0) == pytest.approx(100.0)
    assert A.tresca_combined_stress(-60.0, -100.0) == pytest.approx(100.0)
    # s1, s2 = 15 +- sqrt(25 + 144) = 28, 2: Tresca 28; in-plane form 26
    assert A.tresca_combined_stress(10.0, 20.0, 12.0) == pytest.approx(28.0)
    assert A.tresca_combined_stress(10.0, 20.0, 12.0, in_plane_only=True) == pytest.approx(26.0)
    assert A.von_mises_combined_stress(100.0, 100.0) == pytest.approx(100.0)
    assert A.von_mises_combined_stress(0.0, 0.0, 10.0) == pytest.approx(10 * math.sqrt(3))
    with pytest.raises(ValueError):
        A.restrained_longitudinal_stress(1.0, 0.3, 0.0, 5.0)
