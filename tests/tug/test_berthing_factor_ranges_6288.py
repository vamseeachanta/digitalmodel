"""Issue #6288: berthing energy factors outside their defined ranges are refused.

Ce is the share of kinetic energy left for the fender, so Ce <= 1. Cs and Cc
never raise the energy, so Cs <= 1 and Cc <= 1. Added mass is not negative,
so Cm >= 1. Both energy functions refuse a factor outside these ranges and
keep their answer at the edges.
"""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.hydrodynamics.berthing_energy import berthing_energy
from digitalmodel.tug.fendering import berthing_energy as tug_berthing_energy

ABOVE_ONE = math.nextafter(1.0, 2.0)
BELOW_ONE = math.nextafter(1.0, 0.0)

HYDRO = dict(displacement_t=1000.0, velocity_m_s=0.2, ce=0.5, cm=1.5)
TUG = dict(displacement_t=1000.0, approach_speed_m_s=0.2, fender_rated_energy_kj=100.0)


@pytest.mark.parametrize(
    "name, value",
    [
        ("ce", 1.2),
        ("cs", 1.2),
        ("cc", 1.2),
        ("cm", 0.8),
        ("ce", ABOVE_ONE),
        ("cs", ABOVE_ONE),
        ("cc", ABOVE_ONE),
        ("cm", BELOW_ONE),
        ("ce", np.float64(1.5)),
        ("cm", np.int32(0)),
        ("ce", np.int32(2)),
    ],
)
def test_hydro_refuses_factor_out_of_range(name, value):
    with pytest.raises(ValueError, match=name):
        berthing_energy(**dict(HYDRO, **{name: value}))


def test_hydro_issue_repro_is_refused():
    # Issue repro: returned 23.4 kNm before the fix.
    with pytest.raises(ValueError):
        berthing_energy(1000, 0.2, ce=1.5, cm=0.5, cs=1.2, cc=1.3)


@pytest.mark.parametrize(
    "name, value",
    [
        ("eccentricity_coefficient", 1.2),
        ("softness_coefficient", 1.2),
        ("mass_coefficient", 0.8),
        ("eccentricity_coefficient", ABOVE_ONE),
        ("softness_coefficient", ABOVE_ONE),
        ("mass_coefficient", BELOW_ONE),
        ("eccentricity_coefficient", np.int32(2)),
        ("mass_coefficient", np.float64(0.5)),
    ],
)
def test_tug_refuses_factor_out_of_range(name, value):
    with pytest.raises(ValueError, match=name):
        tug_berthing_energy(**dict(TUG, **{name: value}))


def test_tug_issue_repro_is_refused():
    # Issue repro: returned 18.0 kJ before the fix.
    with pytest.raises(ValueError):
        tug_berthing_energy(1000, 0.2, 100, 0.5, 1.5, 1.2)


def test_edges_keep_their_answer():
    # E = 0.5 x 1000 t x 0.2^2 x 1 x 1 x 1 x 1 = 20 kNm (kJ).
    assert berthing_energy(1000.0, 0.2, ce=1.0, cm=1.0, cs=1.0, cc=1.0) == pytest.approx(20.0)
    r = tug_berthing_energy(1000.0, 0.2, 100.0, 1.0, 1.0, 1.0)
    assert r.berthing_energy_kj == pytest.approx(20.0)


def test_numpy_int32_in_range_matches_float():
    # Cm = 2 and Ce = Cs = Cc = 1 as int32: E = 0.5 x 1000 x 0.04 x 2 = 40.
    e = berthing_energy(1000.0, 0.2, ce=np.int32(1), cm=np.int32(2), cs=np.int32(1), cc=np.int32(1))
    assert e == pytest.approx(40.0)
    r = tug_berthing_energy(1000.0, 0.2, 100.0, np.int32(2), np.int32(1), np.int32(1))
    assert r.berthing_energy_kj == pytest.approx(40.0)


@pytest.mark.parametrize("name", ["ce", "cm", "cs", "cc"])
def test_hydro_nan_factor_still_refused(name):
    with pytest.raises(ValueError, match="finite"):
        berthing_energy(**dict(HYDRO, **{name: math.nan}))
