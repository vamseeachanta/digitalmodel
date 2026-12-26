"""SemiSubmersible refuses inputs that gave NaN or infinite hydrostatics (#7105).

F12: an infinite dimension, mass or coefficient was accepted and gave a NaN or
infinite GM or period while ``feasible`` stayed True; ``column_diameter=True``
was read as a 1 m column. F13: columns that overlap on their ring were
accepted, which counts the shared waterplane and volume twice.
"""

from __future__ import annotations

import math

import pytest
from pydantic import ValidationError

from digitalmodel.floating_wind.floaters import IEA_15MW_RNA, SemiSubmersible

BASE = dict(n_columns=3, column_diameter=12.5, column_radius=40.0, draft=20.0,
            pontoon_height=7.0, pontoon_volume=10000.0, steel_mass_t=4000.0)


@pytest.mark.parametrize("key", ["column_diameter", "column_radius", "draft", "pontoon_height",
                                 "pontoon_volume", "steel_mass_t", "steel_vcg_frac",
                                 "ca_heave", "ca_pitch"])
@pytest.mark.parametrize("value", [math.inf, math.nan])
def test_non_finite_refused(key, value):
    with pytest.raises(ValidationError):
        SemiSubmersible(**{**BASE, key: value})


@pytest.mark.parametrize("key", ["n_columns", "column_diameter", "column_radius", "draft",
                                 "pontoon_height", "pontoon_volume", "steel_mass_t",
                                 "steel_vcg_frac", "ca_heave", "ca_pitch"])
def test_boolean_refused(key):
    with pytest.raises(ValidationError):
        SemiSubmersible(**{**BASE, key: True})


def test_overlapping_columns_refused():
    # Three columns on a 7 m ring are 2 x 7 x sin(60 deg) = 12.12 m apart, less than 12.5 m.
    with pytest.raises(ValidationError, match="overlap"):
        SemiSubmersible(**{**BASE, "column_radius": 7.0})


def test_valid_semi_unchanged():
    props = SemiSubmersible(**BASE).properties(IEA_15MW_RNA)
    assert props.feasible is True
    assert math.isfinite(props.GM_m) and props.GM_m > 0
    assert math.isfinite(props.heave_natural_period_s)
    assert math.isfinite(props.pitch_natural_period_s)
