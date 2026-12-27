# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""ABS lifting-appliance allowables, hand-worked from 2-2/5.5 and 2-2/Table 1.

Source: ABS Guide for Certification of Lifting Appliances, July 2007
(consolidated August 2014). Steel strengths below are synthetic inputs.
"""

import datetime
from decimal import Decimal
from fractions import Fraction

import numpy as np
import pytest

from digitalmodel.lifting_lug.abs_lifting_allowables import (
    abs_lifting_appliance_allowables,
)
from digitalmodel.lifting_lug.assessment import (
    DirectWeld,
    PlateGeometry,
    SlingLoad,
    assess_padeye,
)


def test_ultimate_cap_governs_shipboard_offshore():
    """Fy 355, Fu 490: 0.72*490 = 352.8 < 355, so the design Fy is 352.8.

    Bearing 0.68*352.8 = 239.904; net tension 0.33*352.8 = 116.424;
    tear-out 0.23*490 = 112.7 MPa. No weld allowable is in the guide.
    """
    a = abs_lifting_appliance_allowables(355, 490, "shipboard_offshore")
    assert a.pin_bearing.allowable_mpa == pytest.approx(239.904, rel=1e-12, abs=0)
    assert a.net_tension.allowable_mpa == pytest.approx(116.424, rel=1e-12, abs=0)
    assert a.shear_tearout.allowable_mpa == pytest.approx(112.7, rel=1e-12, abs=0)
    assert a.weld_direct_shear is None
    assert "2-2/Table 1, note 3" in a.pin_bearing.source
    assert "pin-connected members (net area)" in a.net_tension.source
    assert "2-2/Table 1, note 4" in a.shear_tearout.source


def test_yield_governs_heavy_lift():
    """Fy 250, Fu 400: 0.72*400 = 288 > 250, so the design Fy is 250.

    Bearing 0.68*250 = 170; net tension 0.45*250 = 112.5; tear-out
    0.23*400 = 92 MPa.
    """
    a = abs_lifting_appliance_allowables(250, 400, "heavy_lift")
    assert a.pin_bearing.allowable_mpa == pytest.approx(170, rel=1e-12, abs=0)
    assert a.net_tension.allowable_mpa == pytest.approx(112.5, rel=1e-12, abs=0)
    assert a.shear_tearout.allowable_mpa == pytest.approx(92, rel=1e-12, abs=0)
    assert "heavy lift cranes, Sc 0.45" in a.net_tension.source


def test_feeds_assess_padeye():
    """180 kN on the test_assessment plate: 225, 90 and 90 MPa demands.

    Utilizations 225/239.904, 90/116.424 and 90/112.7 are all below 1; the
    weld and ABS compliance stay NOT_EVALUATED.
    """
    result = assess_padeye(
        PlateGeometry(20, 40, 50, 150, 75),
        SlingLoad(100, 1.5, 1.2, "synthetic load case"),
        abs_lifting_appliance_allowables(355, 490, "shipboard_offshore"),
        DirectWeld(200, 8),
    )
    by_name = {c.name: c for c in result.checks}
    assert by_name["pin_bearing"].utilization == pytest.approx(225 / 239.904, rel=1e-12, abs=0)
    assert by_name["net_tension"].utilization == pytest.approx(90 / 116.424, rel=1e-12, abs=0)
    assert by_name["shear_tearout"].utilization == pytest.approx(90 / 112.7, rel=1e-12, abs=0)
    assert by_name["weld_direct_shear"].status == "NOT_EVALUATED"
    assert result.screening_status == "NOT_EVALUATED"


def test_numpy_and_exact_number_types():
    """int32, float64, Decimal and Fraction give the same values as floats."""
    expected = abs_lifting_appliance_allowables(355.0, 490.0, "shipboard_offshore")
    for fy, fu in (
        (np.int32(355), np.int64(490)),
        (np.float64(355), np.array(490.0)),
        (Decimal("355"), Fraction(490)),
    ):
        got = abs_lifting_appliance_allowables(fy, fu, "shipboard_offshore")
        assert got.pin_bearing.allowable_mpa == expected.pin_bearing.allowable_mpa
        assert got.shear_tearout.allowable_mpa == expected.shear_tearout.allowable_mpa


BAD_NUMBERS = [
    True, np.bool_(True), None, "355", 355 + 0j, float("nan"), float("inf"),
    0, -1, np.ma.masked, datetime.timedelta(1), datetime.datetime(2026, 1, 1),
]


@pytest.mark.parametrize("bad", BAD_NUMBERS)
def test_refuses_bad_yield(bad):
    with pytest.raises((TypeError, ValueError), match="yield_mpa"):
        abs_lifting_appliance_allowables(bad, 490, "shipboard_offshore")


@pytest.mark.parametrize("bad", BAD_NUMBERS)
def test_refuses_bad_tensile(bad):
    with pytest.raises((TypeError, ValueError), match="tensile_mpa"):
        abs_lifting_appliance_allowables(355, bad, "shipboard_offshore")


def test_refuses_tensile_below_yield():
    with pytest.raises(ValueError, match="tensile_mpa"):
        abs_lifting_appliance_allowables(355, 300, "shipboard_offshore")


@pytest.mark.parametrize(
    "bad", ["", "Heavy Lift", "heavy_lift ", "offshore", None, True, 1, b"heavy_lift"]
)
def test_refuses_bad_crane_class(bad):
    with pytest.raises((TypeError, ValueError), match="crane_class"):
        abs_lifting_appliance_allowables(355, 490, bad)


def test_every_source_says_the_2014_text_is_superseded():
    """The 1 July 2016 edition changed 2-2/Table 1 and 2-2/5.5.

    Every allowable source must say the 2014 text is superseded, so no
    reader takes these values for the current ABS edition.
    """
    a = abs_lifting_appliance_allowables(355, 490, "shipboard_offshore")
    for limit in (a.pin_bearing, a.net_tension, a.shear_tearout):
        assert "superseded 1 July 2016" in limit.source
    import digitalmodel.lifting_lug.abs_lifting_allowables as mod
    assert "assumed to be the same" not in mod.__doc__
    assert "superseded" in mod.__doc__


@pytest.mark.parametrize(
    "fy, fu",
    [
        (355, Decimal("354.99999999999999999")),
        (Fraction(355) + Fraction(1, 10**17), 355),
        (np.array(2**53 + 1), np.int64(2**53)),
    ],
)
def test_refuses_tensile_below_yield_even_when_floats_tie(fy, fu):
    assert float(fy) == float(fu)
    with pytest.raises(ValueError, match="tensile_mpa"):
        abs_lifting_appliance_allowables(fy, fu, "heavy_lift")


@pytest.mark.parametrize("fy", [5e-324, 1e-323])
def test_refuses_yield_that_loses_precision_in_net_tension(fy):
    # At two float quanta, 0.33 Fy rounds up from 0.66 to one quantum.
    with pytest.raises(ValueError, match="yield_mpa"):
        abs_lifting_appliance_allowables(fy, 490, "shipboard_offshore")


def test_names_crane_class_even_for_an_unprintable_integer():
    with pytest.raises(TypeError, match="crane_class"):
        abs_lifting_appliance_allowables(355, 490, 10**5000)


def test_mixed_grades_do_not_credit_pin_tensile_strength_to_plate():
    # A 250/500 pin has lower yield but higher tensile strength than a
    # 355/420 plate. Note 4 gives 0.23 * 420 = 96.6 MPa for the plate.
    assert "lower of each strength" in abs_lifting_appliance_allowables.__doc__
    a = abs_lifting_appliance_allowables(min(250, 355), min(500, 420), "heavy_lift")
    assert a.shear_tearout.allowable_mpa == pytest.approx(96.6)
