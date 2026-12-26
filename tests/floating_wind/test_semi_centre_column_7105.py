"""SemiSubmersible with an optional centre column (#7105, F14 semi part).

Before this change the semi had no centre column: a hull such as a three-column
semi with a central tower column could not be screened. The hand values below
use only the geometry and ``math``: the centre column pierces the waterline at
the platform centre, so it adds its section to the waterplane, its submerged
length (draft less pontoon height) to the volume, and only its own section
inertia to I_wp (no parallel-axis term).
"""

from __future__ import annotations

import math

import pytest
from pydantic import ValidationError

from digitalmodel.floating_wind.floaters import IEA_15MW_RNA, SemiSubmersible

RHO = 1025.0
BASE = dict(n_columns=3, column_diameter=12.5, column_radius=40.0, draft=20.0,
            pontoon_height=7.0, pontoon_volume=10000.0, steel_mass_t=4000.0)


def test_centre_column_hand_hydrostatics():
    props = SemiSubmersible(**BASE, centre_column_diameter=10.0).properties(IEA_15MW_RNA)
    a, ac, h = math.pi / 4 * 12.5**2, math.pi / 4 * 10.0**2, 20.0 - 7.0
    volume = 3 * a * h + ac * h + 10000.0
    i_wp = 3 * math.pi * 12.5**4 / 64 + a * 40.0**2 * 1.5 + math.pi * 10.0**4 / 64
    kb = (10000.0 * 3.5 + (3 * a + ac) * h * (7.0 + h / 2)) / volume
    assert props.waterplane_area_m2 == pytest.approx(3 * a + ac, rel=1e-12)
    assert props.displacement_t == pytest.approx(RHO * volume / 1000.0, rel=1e-12)
    assert props.BM_m == pytest.approx(i_wp / volume, rel=1e-12)
    assert props.KB_m == pytest.approx(kb, rel=1e-12)


def test_no_centre_column_is_the_revision_d_semi():
    assert (SemiSubmersible(**BASE).properties(IEA_15MW_RNA)
            == SemiSubmersible(**BASE, centre_column_diameter=None).properties(IEA_15MW_RNA))


@pytest.mark.parametrize("value", [0.0, -1.0, math.inf, math.nan, True])
def test_bad_centre_column_refused(value):
    with pytest.raises(ValidationError):
        SemiSubmersible(**BASE, centre_column_diameter=value)


def test_centre_column_overlapping_outer_columns_refused():
    # Ring columns at R = 40 m with D = 12.5 m: a 70 m centre column reaches
    # 35 m, past the 33.75 m inner edge of the ring columns.
    with pytest.raises(ValidationError, match="centre column"):
        SemiSubmersible(**BASE, centre_column_diameter=70.0)
