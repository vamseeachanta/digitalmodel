# ABOUTME: #6739 -- check_panel carries the plate check's not_evaluated (sigma_y)
# ABOUTME: into PanelBucklingResult when the girder flag admits a nonzero sigma_y.
"""Stiffened-panel results name a nonzero sigma_y as not evaluated (#6739).

``check_plate_buckling`` has no biaxial interaction, so ``sigma_y`` does not
enter the plate-field utilisation. ``check_panel`` accepts a nonzero sigma_y
only with ``sigma_y_carried_by_girder=True`` and then re-runs that plate
check; it must carry the flag, otherwise the panel reads as a full pass.
Numbers are unchanged.
"""

import math

import numpy as np
import pytest

from digitalmodel.structural.structural_analysis.models import STEEL_S355
from digitalmodel.structural.structural_analysis.panel_buckling import (
    StiffenedPanelBucklingAnalyzer,
    StiffenedPanelGeometry,
    StiffenerGeometry,
)

STIFFENER = StiffenerGeometry(web_height=200.0, web_thickness=10.0,
                              flange_width=0.0, flange_thickness=0.0,
                              spacing=800.0, section_type="flatbar")
PANEL = StiffenedPanelGeometry(plate_length=2400.0, plate_thickness=12.0,
                               stiffener=STIFFENER)
ANALYZER = StiffenedPanelBucklingAnalyzer(STEEL_S355)


def _check(**kw):
    args = dict(sigma_x=100.0, tau=30.0)
    args.update(kw)
    return ANALYZER.check_panel(PANEL, **args)


def test_nonzero_sigma_y_with_girder_flag_is_not_evaluated():
    base = _check(sigma_y_carried_by_girder=True)
    res = _check(sigma_y=50.0, sigma_y_carried_by_girder=True)
    assert res.not_evaluated == ("sigma_y",)
    assert res.details["not_evaluated"] == ["sigma_y"]
    # Numbers unchanged: sigma_y does not enter the plate or column checks.
    assert res.plate_utilization == base.plate_utilization
    assert res.column_utilization == base.column_utilization
    # Without the girder flag a nonzero sigma_y is still refused.
    with pytest.raises(ValueError, match="sigma_y"):
        _check(sigma_y=50.0)


def test_zero_sigma_y_is_fully_evaluated():
    res = _check()
    assert res.not_evaluated == ()
    assert res.details["not_evaluated"] == []
    res = _check(sigma_y=0.0, sigma_y_carried_by_girder=True)
    assert res.not_evaluated == ()


def test_numpy_integer_inputs_accepted():
    ref = _check(sigma_y=50.0, sigma_y_carried_by_girder=True)
    res = _check(sigma_x=np.int32(100), sigma_y=np.int32(50),
                 tau=np.int64(30), sigma_y_carried_by_girder=np.bool_(True))
    assert res.utilization == ref.utilization
    assert res.not_evaluated == ("sigma_y",)


# sigma_x, sigma_y and tau were already refused by the plate check; these are
# the inputs check_panel itself now checks with digitalmodel.common.validate.
@pytest.mark.parametrize("bad", [True, np.bool_(False), None, "100",
                                 1 + 2j, math.nan, math.inf, np.ma.masked])
def test_bad_z_star_refused(bad):
    with pytest.raises((TypeError, ValueError), match="z_star"):
        _check(z_star=bad)


@pytest.mark.parametrize("bad", [True, np.bool_(False)])
def test_boolean_lateral_pressure_refused(bad):
    with pytest.raises(TypeError, match="lateral_pressure"):
        _check(lateral_pressure=bad)


@pytest.mark.parametrize("bad", [1, 0, None, "yes", 1.0])
def test_girder_flag_must_be_boolean(bad):
    with pytest.raises(TypeError, match="sigma_y_carried_by_girder"):
        _check(sigma_y_carried_by_girder=bad)
