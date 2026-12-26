"""Hand-worked checks of the stay-cable vibration screens (FHWA-HRT-05-083 forms)."""
import math

import pytest

from digitalmodel.wind import cable_vibration as C


def test_scruton_and_category():
    sc = C.cable_scruton_number(50.0, 0.005, 1.25, 0.2)
    assert sc == pytest.approx(50 * 0.005 / (1.25 * 0.04))  # 5.0
    assert C.fhwa_mass_damping_category(12.0) == "unlikely"
    assert C.fhwa_mass_damping_category(7.0) == "possible"
    assert C.fhwa_mass_damping_category(3.0) == "probable"


def test_speeds_and_numbers():
    assert C.galloping_critical_speed(40.0, 1.0, 0.2, 4.0) == pytest.approx(16.0)
    assert C.reduced_velocity(10.0, 2.0, 0.25) == pytest.approx(20.0)
    assert C.reynolds_number(10.0, 0.15, 1.5e-5) == pytest.approx(1.0e5)
    y = C.vortex_resonance_amplitude(0.2, 0.3, 5.0, 0.2)
    assert y == pytest.approx(0.2 * 0.3 / 5.0 * 25 / (4 * math.pi**3))
    assert C.vortex_resonance_amplitude(0.2, 0.3, 5.0, 0.2, coefficient=0.01) == pytest.approx(0.2 * 0.3 / 5 * 25 * 0.01)


def test_inclination_and_ellipticity():
    # 45 deg in both orthogonal vertical planes: tan(theta) = 1/sqrt(2)
    assert C.effective_inclination_deg(45.0, 45.0) == pytest.approx(math.degrees(math.atan(1 / math.sqrt(2))))
    assert C.effective_inclination_deg(90.0, 90.0) == pytest.approx(90.0)
    assert C.horizontal_section_ellipticity(30.0) == pytest.approx(2.0)
    with pytest.raises(ValueError):
        C.horizontal_section_ellipticity(0.0)
