"""Array, dynamics and tensioner examples, hand calculations in SI."""

import math

import pytest

from digitalmodel.subsea.riser import array, dynamics, tlp


def test_array():
    assert array.equivalent_diameter(4, 0.5) == 1
    assert array.de_equivalencing_factor(4) == 0.5
    assert array.hydrodynamic_shadow_factor(1) == 0
    assert not array.check_minimum_spacing(0.9, 0.3)
    assert array.check_minimum_spacing(math.nextafter(0.9, 1), 0.3)


def test_dynamics():
    # At 60 degrees cos(theta) = 1/2, so H = w * depth.
    assert dynamics.tow_out_catenary_tension(10, 20, 60) == pytest.approx(200)
    assert dynamics.hydrodynamic_damping_ratio(1, 1000, 1, 2, 500, 1) == pytest.approx(
        1 / math.pi
    )
    assert dynamics.viv_fatigue_correction_factor(2, 8) == 0.25
    assert dynamics.norton_drag_coefficient(350000) == pytest.approx(0.85)
    assert dynamics.vandiver_added_mass_coefficient() == 1
    assert dynamics.smith_residual_collapse_factor(0.01) == 0.98
    with pytest.raises(NotImplementedError, match="withdrawn"):
        dynamics.crossflow_psd_amplitude(1, 1000, 1, 2, 500, 1)


def test_tensioner():
    # 3-4-5 triangle after heave. Nominal length 2 m, new length 5 m.
    assert tlp.riser_tensioner_stroke(2, -1, 4) == 3
    assert tlp.riser_interference_check(0.2, 0.4, 0.4, 0.1) == (False, 0.1)
    assert tlp.critical_damping_ratio(2, 4, 1) == 0.5
