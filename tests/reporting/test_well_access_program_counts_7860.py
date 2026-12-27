# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""F4 of the well_access module report (#7860): the well count is a whole number.

WellProgram accepted ``n_wells=True`` (one well) and fractional counts such as
2.5, and the router truncated a configured 2.5 wells to 2 without a message.
"""
from __future__ import annotations

from fractions import Fraction

import numpy as np
import pytest

from digitalmodel.well_access import AccessClass, WellProgram
from digitalmodel.well_access.router import router

DRY = AccessClass.DRY_TREE_TLP


@pytest.mark.parametrize("count", [True, False, 2.5, 0.5, Fraction(5, 2), float("nan"),
                                   float("inf"), "4", None])
def test_well_program_refuses_non_integer_counts(count):
    with pytest.raises(ValueError, match="n_wells"):
        WellProgram(count, 20, DRY)


@pytest.mark.parametrize("count", [1, 10, np.int64(4)])
def test_well_program_accepts_whole_counts(count):
    assert WellProgram(count, 20, DRY).n_wells == count


@pytest.mark.parametrize("count", [0, -3])
def test_well_program_still_refuses_non_positive_counts(count):
    with pytest.raises(ValueError, match="n_wells must be > 0"):
        WellProgram(count, 20, DRY)


def test_router_refuses_fractional_configured_count():
    cfg = {"well_access": {"well_program": {"n_wells": 2.5, "field_life_years": 20,
                                            "access_class": "dry_tree_tlp"}}}
    with pytest.raises(ValueError, match="n_wells"):
        router(cfg)
