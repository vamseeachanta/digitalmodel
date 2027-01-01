"""#7662 follow-up: the allowable in the stress-joint screen is a caller value.

The docstring credited API STD 2RD with a "basic allowable times a design case
factor" form. That form is not confirmed in STD 2RD: BSEE's slide on the 2nd
edition (P. Stanton, 28 Jan 2014, p. 12) gives Method 1 as a working stress
check of tension and moment utilisation against the pressures, with a single
design factor. The docstring now marks the allowable as assumed. The domain
tests pin the refusals of ``validate.positive`` for the allowable.
"""
from __future__ import annotations

import datetime
import inspect

import numpy as np
import pytest

from digitalmodel.subsea.riser import ttr_stress_joint
from digitalmodel.subsea.riser.ttr_stress_joint import screen_ttr_tapered_stress_joint

# Synthetic case of test_ttr_joint_utilisation_7292.py.
CASE = dict(
    length_m=1500.0, outer_diameter_m=0.27305, wall_thickness_m=0.020244, inner_strings=(),
    steel_density_kg_m3=7850.0, youngs_modulus_pa=207.0e9,
    contents_density_kg_m3=800.0, seawater_density_kg_m3=1025.0,
    top_offset_m=45.0, current_load_n_per_m=40.0, minimum_tension_factor=1.3,
    stroke_capacity_m=7.5, tension_factor=1.4,
    stress_joint_length_m=15.0, stress_joint_base_wall_thickness_m=0.050,
    top_internal_pressure_pa=5.0e6,
)
ALLOW = 300.0e6  # assumed allowable von Mises stress [Pa]


def _doc() -> str:
    return " ".join(inspect.getdoc(screen_ttr_tapered_stress_joint).split())


def test_docstring_does_not_credit_std_2rd_with_the_1998_allowable_form():
    doc = _doc().lower()
    assert "basic allowable" not in doc
    assert "design case factor" not in doc
    assert "allowable_stress_pa`` (caller value, assumed" in doc


def test_module_holds_no_allowable_or_factor_value():
    src = inspect.getsource(ttr_stress_joint)
    for text in ("0.80", "0.90", "0.67"):
        assert text not in src


@pytest.mark.parametrize("value, exc", [
    (float("nan"), ValueError), (float("inf"), ValueError), (0.0, ValueError), (-1.0, ValueError),
    (True, TypeError), (np.True_, TypeError), (np.ma.masked, TypeError),
    (np.timedelta64(300_000_000, "ns"), TypeError), (datetime.timedelta(days=1), TypeError),
    (datetime.datetime(2026, 1, 1), TypeError), (3e8 + 0j, TypeError), ("3e8", TypeError),
    ("3e8x", TypeError),
])
def test_allowable_outside_its_domain_is_refused(value, exc):
    with pytest.raises(exc):
        screen_ttr_tapered_stress_joint(**CASE, allowable_stress_pa=value)


@pytest.mark.parametrize("value", [ALLOW, int(ALLOW), np.int64(ALLOW), np.float32(ALLOW)])
def test_allowable_real_number_types_give_the_same_utilisation(value):
    ref = screen_ttr_tapered_stress_joint(**CASE, allowable_stress_pa=ALLOW)
    r = screen_ttr_tapered_stress_joint(**CASE, allowable_stress_pa=value)
    # 3e8 is exact in float32, so every type gives the same value.
    assert r.peak_joint_von_mises_utilisation == ref.peak_joint_von_mises_utilisation
