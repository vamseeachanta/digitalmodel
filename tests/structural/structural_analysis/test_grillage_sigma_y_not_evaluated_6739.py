# ABOUTME: #6739 -- check_grillage carries the plate-field not_evaluated (sigma_y)
# ABOUTME: into GrillageBucklingResult; utilisations are unchanged.
"""Grillage results name a nonzero sigma_y as not evaluated (#6739).

The plate-field mode delegates to ``check_plate_buckling``, which has no
biaxial interaction, and the longitudinal-stiffener mode re-runs that plate
check through ``check_panel``. Both flag a nonzero ``sigma_y`` as not
evaluated; ``check_grillage`` must carry the flag, otherwise the grillage
reads as a full pass. The transverse-frame mode does load sigma_y. Numbers
are unchanged.
"""

import math

import numpy as np
import pytest

from digitalmodel.structural.structural_analysis.grillage_buckling import (
    GrillageBucklingAnalyzer,
    GrillageGeometry,
)
from digitalmodel.structural.structural_analysis.models import STEEL_AH36
from digitalmodel.structural.structural_analysis.panel_buckling import (
    StiffenerGeometry,
)

GRILLAGE = GrillageGeometry(
    length_x=14400,
    width_y=3600,
    plate_thickness=10,
    longitudinal=StiffenerGeometry(
        web_height=150, web_thickness=10, flange_width=0, flange_thickness=0,
        spacing=600, section_type="flatbar",
    ),
    transverse=StiffenerGeometry(
        web_height=250, web_thickness=12, flange_width=0, flange_thickness=0,
        spacing=1800, section_type="flatbar",
    ),
)
ANALYZER = GrillageBucklingAnalyzer(STEEL_AH36)


def _check(**kw):
    args = dict(sigma_x=120.0, tau=20.0)
    args.update(kw)
    return ANALYZER.check_grillage(GRILLAGE, **args)


def test_nonzero_sigma_y_is_not_evaluated_by_plate_modes():
    base = _check()
    res = _check(sigma_y=50.0)
    assert res.not_evaluated == ("sigma_y",)
    assert res.details["not_evaluated"] == ["sigma_y"]
    assert res.details["not_evaluated_by_mode"] == {
        "plate_field": ["sigma_y"],
        "longitudinal_stiffener": ["sigma_y"],
    }
    # Numbers unchanged: sigma_y does not enter the plate or longitudinal modes.
    assert res.plate_utilization == base.plate_utilization
    assert res.longitudinal_utilization == base.longitudinal_utilization
    assert res.overall_utilization == base.overall_utilization


def test_zero_sigma_y_is_fully_evaluated():
    res = _check()
    assert res.not_evaluated == ()
    assert res.details["not_evaluated"] == []
    assert res.details["not_evaluated_by_mode"] == {}


def test_numpy_integer_inputs_accepted():
    ref = _check(sigma_y=50.0)
    res = ANALYZER.check_grillage(
        GRILLAGE, np.int32(120), sigma_y=np.int32(50), tau=np.int64(20),
        gamma_m=np.float64(1.15),
    )
    assert res.utilization == ref.utilization
    assert res.not_evaluated == ("sigma_y",)


@pytest.mark.parametrize("name", ["sigma_x", "sigma_y", "tau", "gamma_m"])
@pytest.mark.parametrize("bad", [True, np.bool_(False), None, "100",
                                 1 + 2j, math.nan, math.inf, np.ma.masked])
def test_bad_scalar_inputs_refused(name, bad):
    with pytest.raises((TypeError, ValueError)):
        _check(**{name: bad})
