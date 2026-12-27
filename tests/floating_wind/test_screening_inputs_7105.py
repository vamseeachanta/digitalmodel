# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Fail-open inputs of the floating-wind concept screen (#7105, report revision C).

Before the fix, an infinite peak period gave a dynamic amplification of 1.0 and
passed the motion check; ``tp_s=True`` was read as 1 s; a reversed or NaN modal
band let a spar with natural periods of 30.3 s and 33.3 s pass a 5-40 s band;
infinite limits made the checks vacuous; an empty load-case list raised a bare
``min()`` error.
"""

import math
from collections import namedtuple

import numpy as np
import pytest
from pydantic import ValidationError

from digitalmodel.floating_wind.floaters import IEA_15MW_RNA
from digitalmodel.floating_wind.screening import LoadCase, ScreeningCriteria, screen_concept

SPAR = {"diameter": 15.0, "draft": 120.0, "steel_mass_t": 3000.0}


@pytest.mark.parametrize("field, value", [
    ("tp_s", math.inf), ("tp_s", math.nan), ("tp_s", True),
    ("tp_s", np.bool_(True)), ("tp_s", np.array(True)),
    ("hs_m", math.inf), ("hs_m", True),
    ("steady_load_kN", math.inf), ("steady_load_kN", math.nan), ("steady_load_kN", False),
])
def test_load_case_refuses_non_finite_and_boolean(field, value):
    kwargs = {"name": "a", "hs_m": 5.0, "tp_s": 10.0, field: value}
    with pytest.raises(ValidationError):
        LoadCase(**kwargs)


@pytest.mark.parametrize("kwargs", [
    {"modal_band_s": (40.0, 5.0)},
    {"modal_band_s": (5.0, 5.0)},
    {"modal_band_s": (math.nan, math.nan)},
    {"modal_band_s": (0.0, 16.0)},
    {"modal_band_s": (5.0, math.inf)},
    {"gm_min_m": math.nan},
    {"gm_min_m": -math.inf},
    {"gm_min_m": True},
    {"gm_min_m": np.bool_(True)},
    {"modal_band_s": iter([True, 16])},
    {"modal_band_s": (np.bool_(True), 16)},
    {"daf_limit": math.inf},
    {"damping_ratio": True},
    {"max_offset_m": math.inf},
    {"max_offset_m": 0.0},
    {"mooring_stiffness_kN_per_m": 100.0},
    {"max_offset_m": 10.0},
])
def test_criteria_refuse_vacuous_or_malformed_limits(kwargs):
    with pytest.raises(ValidationError):
        ScreeningCriteria(**kwargs)


def test_named_tuple_modal_band():
    Band = namedtuple("Band", "low high")
    criteria = ScreeningCriteria(modal_band_s=Band(5, 16))
    assert criteria.modal_band_s == (5.0, 16.0)


def test_reversed_band_no_longer_hides_a_spar_in_band():
    # The spar's periods (30.3 s heave, 33.3 s pitch) lie inside 5-40 s.
    result = screen_concept("spar", SPAR, [], IEA_15MW_RNA,
                            [LoadCase(name="a", hs_m=5.0, tp_s=10.0)],
                            ScreeningCriteria(modal_band_s=(5.0, 40.0)))
    modal = next(c for c in result.variants[0].checks if c.name == "modal")
    assert not modal.passed
    assert modal.value == pytest.approx(30.296115936871924, rel=1e-12)
    assert modal.margin == pytest.approx(modal.value - 40)


def test_empty_load_cases_is_refused_with_a_reason():
    with pytest.raises(ValueError, match="at least one load case"):
        screen_concept("spar", SPAR, [], IEA_15MW_RNA, [])
