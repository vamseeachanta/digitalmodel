"""F27 (#7103 revision L): scour.py read a boolean as a number.

The shared checks of ``scour.py`` used ``math.isfinite`` and a sign test,
which accept a boolean: ``pipeline_scour_depth(True, ...)`` screened a 1 m
pipe, and ``critical_sediment_motion`` took True as a 1 m grain. A text
value raised TypeError where the module promises ValueError.

Hand values: tau_cr = theta (rho_s - rho_w) g d50 and u*_cr = sqrt(tau_cr /
rho_w) (USACE HEC-RAS 2D Sediment Technical Reference Manual v6.4.1, 2023,
section 2.14.1 eq. 132 and section 2.13.1); Ucrit = 31.08 sqrt(theta) h^(1/6)
d50^(1/3) (FHWA-RD-03-052, 2005, chapter 5, eq. 3, SI); KC = Uw T / D.
The inputs are synthetic.
"""

import math

import pytest

from digitalmodel.geotechnical import scour

MOTION = {
    "sediment_d50_m": 0.0002,
    "sediment_density_kg_m3": 2650.0,
    "water_density_kg_m3": 1025.0,
    "critical_shields_parameter": 0.047,
    "gravity_ms2": 9.81,
}
PIPE = {
    "pipe_od_m": 0.5,
    "current_velocity_ms": 0.3,
    "wave_orbital_velocity_ms": 0.6,
    "sediment_d50_mm": 0.2,
    "burial_ratio": 0.0,
    "wave_period_s": 8.0,
    "water_depth_m": 50.0,
    "critical_shields_parameter": 0.047,
}


@pytest.mark.parametrize("name", sorted(MOTION))
@pytest.mark.parametrize("bad", [True, "0.1", None])
def test_motion_refuses_non_numbers(name, bad):
    with pytest.raises(ValueError):
        scour.critical_sediment_motion(**{**MOTION, name: bad})


@pytest.mark.parametrize("name", sorted(PIPE))
@pytest.mark.parametrize("bad", [True, "0.1"])
def test_pipeline_refuses_non_numbers(name, bad):
    with pytest.raises(ValueError):
        scour.pipeline_scour_depth(**{**PIPE, name: bad})


def test_critical_current_refuses_boolean():
    with pytest.raises(ValueError):
        scour.critical_current_velocity(
            sediment_d50_mm=True, water_depth_m=50.0, critical_shields_parameter=0.047)


def test_motion_hand_values():
    out = scour.critical_sediment_motion(**MOTION)
    tau = 0.047 * (2650.0 - 1025.0) * 9.81 * 0.0002
    assert tau == pytest.approx(0.14984775, rel=1e-12)
    assert out.critical_shear_stress_pa == pytest.approx(tau, rel=1e-12)
    assert out.critical_shear_velocity_ms == pytest.approx(math.sqrt(tau / 1025.0), rel=1e-12)


def test_pipeline_hand_values():
    out = scour.pipeline_scour_depth(**PIPE)
    ucr = 31.08 * math.sqrt(0.047) * 50.0 ** (1.0 / 6.0) * 0.0002 ** (1.0 / 3.0)
    assert out.keulegan_carpenter == pytest.approx(0.6 * 8.0 / 0.5, rel=1e-12)
    assert out.current_wave_ratio == pytest.approx(1.0 / 3.0, rel=1e-12)
    assert out.critical_velocity_ms == pytest.approx(ucr, rel=1e-12)
    assert out.sediment_motion_status == ("AT_OR_ABOVE_THRESHOLD" if 0.3 >= ucr else "BELOW_THRESHOLD")
    assert out.scour_depth_m is None and out.status == "NOT_EVALUATED"


@pytest.mark.parametrize("name", ["depth_below_scour_base_m", "scour_depth_m"])
@pytest.mark.parametrize("bad", [True, "1"])
def test_post_scour_stress_refuses_non_numeric_depth(name, bad):
    inputs = dict(depth_below_scour_base_m=1.0, scour_depth_m=2.0, pile_diameter_m=3.0,
                  effective_unit_weight_kn_m3=10.0, top_width_m=None)
    assert scour.post_scour_vertical_stress_kpa(**inputs) == 10.0  # gamma' z' in kPa
    with pytest.raises(ValueError, match=name):
        scour.post_scour_vertical_stress_kpa(**{**inputs, name: bad})
