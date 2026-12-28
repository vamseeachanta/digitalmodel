"""Hand checks for synthetic two-leg lifts and response inputs."""
import math

import numpy as np
import pytest

from digitalmodel.marine_ops.installation import crane_tip_motion as motion
from digitalmodel.marine_ops.installation import fibre_sling as fibre
from digitalmodel.marine_ops.installation.go_no_go import evaluate_go_no_go


def lift(load=None, kg=50000, hs=.5, strain=.045, radius=1.5):
    pipe = {} if radius is None else dict(od_m=.30, bend_radius_m=radius)
    results = dict(weight_check=dict(grand_total_kg=kg), pipe_properties=pipe,
                   config=dict(sling_elongation=strain, pipe_od_inch=12, pipe_bend_radius_inch=36))
    decision = evaluate_go_no_go("synthetic", results, conditions={"hs_m": hs},
                                 sz_crane_swl_te=100, dz_crane_swl_te=100, daf_min=1.5,
                                 dynamic_factor=1.5, sling_mbl_te=250, sling_static_load_te=load)
    return {c.name.split(" (")[0]: c for c in decision.criteria}


def test_need_leg_load():
    assert lift()["Sling safety factor"].state.name == "FAIL"


def test_sloping_legs():
    checks = lift(50 / (2 * math.sin(math.radians(20))))
    for key, expected in (("Sling safety factor", 3.4202), ("Sling stiffness adequacy", 76.0045)):
        assert checks[key].value == pytest.approx(expected, abs=.0001)
        assert checks[key].state.name == "FAIL"


def test_configured_pipe_dimensions():
    checks = lift(50, radius=None)
    assert checks["Minimum bend radius compliance"].value == pytest.approx(.9144)
    assert checks["Minimum bend radius factor"].value == pytest.approx(3)


def test_mandatory_minima():
    checks = lift(65, radius=1.2)
    assert checks["Sling safety factor"].value == pytest.approx(250/65)
    for key in ("Sling safety factor", "Minimum bend radius compliance"):
        assert checks[key].state.name == "FAIL"


@pytest.mark.parametrize("inputs", [dict(kg=True), dict(hs=False), dict(strain=0)])
def test_invalid_measurement(inputs):
    with pytest.raises((ValueError, TypeError)):
        lift(50, **inputs)


@pytest.mark.parametrize("grid,n", [([.4, 1.2, .8], 3), ([], 0), ([.8], 1), ([.4, .8], 1)])
def test_crane_grid(grid, n):
    acceleration = motion.crane_tip_significant_acceleration
    with pytest.raises(ValueError):
        acceleration(np.ones(n), 2, 8, np.array(grid), "pm")
    # Two trapezoids of width 0.4 rad/s for the PM fourth moment.
    assert acceleration(np.ones(3), 2, 8, np.array([.4, .8, 1.2]), "pm") == pytest.approx(.74158, abs=5e-6)


@pytest.mark.parametrize("fraction,strain", [(20, .01), (.2, -.01), (0, .01)])
def test_catalogue_fraction(fraction, strain):
    with pytest.raises(ValueError):
        fibre.axial_stiffness_from_break_fraction(10000, fraction, strain)
    assert fibre.axial_stiffness_from_break_fraction(10000, .2, .01) == 200000


def test_fill_fraction():
    with pytest.raises(ValueError):
        fibre.rope_effective_area(20, 1, 63)
    assert fibre.rope_effective_area(20, 1, .63) == pytest.approx(63*math.pi)
