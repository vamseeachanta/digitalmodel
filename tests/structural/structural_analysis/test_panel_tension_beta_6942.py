# ABOUTME: #6942 regression: tension or negative shear in the Eq. 7.35 beta
# ABOUTME: interaction crashed torsional_buckling with a complex power.
"""Tension terms in the plate rotational-restraint coefficient beta (#6942).

``(sigma / fEp) ** c`` with a negative ratio and a non-integer ``c = 2 - s/l``
is complex, so ``math.sqrt`` raised ``TypeError``. The fixed solver takes the
shear term by magnitude and, when sigma_x or sigma_y is tensile, uses
beta = 1.0 (the Sec. 7.5.2 value and the minimum of beta = (3C + 0.2) / (C + 0.2)
over C >= 0).
"""

import math

import numpy as np
import pytest

from digitalmodel.structural.structural_analysis.grillage_buckling import (
    GrillageBucklingAnalyzer,
    GrillageGeometry,
)
from digitalmodel.structural.structural_analysis.models import STEEL_AH36, STEEL_S355
from digitalmodel.structural.structural_analysis.panel_buckling import (
    StiffenedPanelBucklingAnalyzer,
    StiffenedPanelGeometry,
    StiffenerGeometry,
)


def _issue_panel():
    """Issue #6942 panel: plate 2400 x 12 mm, flat bar 200 x 10 mm at 800 mm."""
    stiff = StiffenerGeometry(
        web_height=200.0, web_thickness=10.0, flange_width=0.0,
        flange_thickness=0.0, spacing=800.0, section_type="flatbar",
    )
    return StiffenedPanelGeometry(plate_length=2400.0, plate_thickness=12.0, stiffener=stiff)


@pytest.fixture
def an():
    return StiffenedPanelBucklingAnalyzer(STEEL_S355)


def test_check_panel_transverse_tension_does_not_crash(an):
    res = an.check_panel(
        _issue_panel(), 100.0, sigma_y=-40.0, tau=30.0, sigma_y_carried_by_girder=True
    )
    tors = res.details["torsional"]
    assert tors["beta"] == 1.0
    assert tors["beta_basis"] == "tension: Sec. 7.5.2 beta = 1.0"
    assert math.isfinite(res.utilization)


def test_compression_result_unchanged(an):
    """Pinned issue value for sigma_y = 0 (main before the fix)."""
    res = an.check_panel(
        _issue_panel(), 100.0, sigma_y=0.0, tau=30.0, sigma_y_carried_by_girder=True
    )
    assert res.utilization == pytest.approx(1.2427738980335419, rel=1e-12)
    assert res.details["torsional"]["beta_basis"] == "Eq. 7.35"


def test_tension_beta_is_lower_bound_of_eq_7_35(an):
    """beta = 1.0 under tension never exceeds the Eq. 7.35 value at zero sigma_y."""
    p = _issue_panel()
    ten = an.torsional_buckling(p, 100.0, sigma_y=-40.0, tau=30.0)
    zero = an.torsional_buckling(p, 100.0, sigma_y=0.0, tau=30.0)
    assert ten["beta"] <= zero["beta"]
    assert ten["fT"] <= zero["fT"]


def test_longitudinal_tension_gives_zero_utilisation(an):
    tors = an.torsional_buckling(_issue_panel(), -50.0, tau=30.0)
    assert tors["beta"] == 1.0
    assert tors["utilization"] == 0.0


def test_shear_sign_does_not_change_result(an):
    p = _issue_panel()
    pos = an.torsional_buckling(p, 100.0, tau=30.0)
    neg = an.torsional_buckling(p, 100.0, tau=-30.0)
    assert neg == pos


def test_numpy_integer_stresses_accepted(an):
    p = _issue_panel()
    a = an.torsional_buckling(p, np.int32(100), sigma_y=np.int32(-40), tau=np.int64(30))
    b = an.torsional_buckling(p, 100.0, sigma_y=-40.0, tau=30.0)
    assert a == b


@pytest.mark.parametrize("name", ["sigma_x", "sigma_y", "tau", "beta", "torsional_length"])
@pytest.mark.parametrize(
    "bad", [float("nan"), float("inf"), True, np.bool_(True), None, 1 + 2j, "100",
            np.ma.masked, np.timedelta64(1, "s"), np.datetime64("2026-01-01")],
)
def test_torsional_buckling_refuses_bad_inputs(an, name, bad):
    if bad is None and name in ("beta", "torsional_length"):
        pytest.skip("None is the documented default for this argument")
    kwargs = {"sigma_x": 100.0, "sigma_y": 0.0, "tau": 30.0}
    kwargs[name] = bad
    with pytest.raises((TypeError, ValueError)):
        an.torsional_buckling(_issue_panel(), **kwargs)


@pytest.mark.parametrize("name", ["beta", "torsional_length", "gamma_m"])
@pytest.mark.parametrize("bad", [0.0, -1.0])
def test_torsional_buckling_refuses_non_positive(an, name, bad):
    with pytest.raises(ValueError):
        an.torsional_buckling(_issue_panel(), 100.0, **{name: bad})


def test_grillage_with_transverse_tension_does_not_crash():
    long = StiffenerGeometry(150, 10, 0, 0, 600, section_type="flatbar")
    trans = StiffenerGeometry(250, 12, 0, 0, 2400, section_type="flatbar")
    g = GrillageGeometry(length_x=9600, width_y=3600, plate_thickness=10,
                         longitudinal=long, transverse=trans)
    res = GrillageBucklingAnalyzer(STEEL_AH36).check_grillage(g, 80.0, sigma_y=-30.0, tau=-10.0)
    assert math.isfinite(res.utilization)
    # Transverse tension gives no axial demand in the compression-only mode.
    assert res.details["transverse_column_result"].utilization == 0.0
