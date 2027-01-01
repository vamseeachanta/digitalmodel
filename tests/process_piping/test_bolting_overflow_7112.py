"""check_bolt_up refuses overflow with ValueError instead of OverflowError or inf (#7112, F12)."""

import math

import pytest

from digitalmodel.process_piping.bolting import BoltUp, check_bolt_up

# Synthetic joint of the module report, revision F (H16); not maker or PCC-1 values.
JOINT = dict(facing="rf_spiral_wound", bolt_count=8, bolt_area_m2=1.0e-4,
             bolt_diameter_m=0.016, target_bolt_stress_pa=300e6,
             maximum_bolt_stress_pa=400e6, minimum_bolt_stress_pa=200e6,
             nut_factor=0.2, gasket_contact_area_m2=4.0e-3,
             gasket_seating_min_pa=40e6, gasket_operating_min_pa=20e6,
             gasket_max_pa=100e6, retained_load_fraction=0.8,
             flange_load_limit_n=300e3, pressure_pa=2e6,
             gasket_inside_diameter_m=0.1, effective_gasket_width_m=0.008,
             gasket_reaction_diameter_m=0.12, gasket_m=3.0, gasket_y_pa=20e6)


def test_base_joint_unchanged():
    # H16: F = 8 x 1e-4 x 300e6 = 240 kN; torque 0.2 x 30 000 x 0.016 = 96 N m.
    r = check_bolt_up(BoltUp(**JOINT))
    assert r.assembly_load_n == pytest.approx(240e3, rel=1e-12)
    assert r.torque_per_bolt_nm == pytest.approx(96.0, rel=1e-12)
    assert all(r.checks.values())


def test_bolt_count_too_large_for_a_float_is_a_value_error():
    # F12: bolt_count=10**400 raised OverflowError: int too large to convert to float.
    with pytest.raises(ValueError, match="bolt_count"):
        check_bolt_up(BoltUp(**{**JOINT, "bolt_count": 10**400}))


@pytest.mark.parametrize("change", [
    # F12: a subnormal gasket area gave an infinite assembly gasket stress.
    {"gasket_contact_area_m2": 5e-324},
    # F12: 1e300 Pa over 10**10 bolts gave a finite load but an infinite gasket stress.
    {"bolt_count": 10**10, "target_bolt_stress_pa": 1e300,
     "maximum_bolt_stress_pa": 1e308, "minimum_bolt_stress_pa": 1.0,
     "gasket_max_pa": 1e308, "flange_load_limit_n": 1e308},
    # F12: a 1e300 Pa pressure with m = 1e11 gave an infinite Appendix 2 load Wm1.
    {"pressure_pa": 1e300, "gasket_m": 1e11},
])
def test_overflowing_result_is_refused(change):
    with pytest.raises(ValueError, match="overflow"):
        check_bolt_up(BoltUp(**{**JOINT, **change}))


def test_returned_values_are_finite_near_the_top_of_the_range():
    r = check_bolt_up(BoltUp(**{**JOINT, "bolt_count": 10**6}))
    assert all(math.isfinite(v) for v in (
        r.assembly_load_n, r.torque_per_bolt_nm, r.assembly_gasket_stress_pa,
        r.residual_gasket_stress_pa, r.seating_design_load_n, r.operating_design_load_n))
