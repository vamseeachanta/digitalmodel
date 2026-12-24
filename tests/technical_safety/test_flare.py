"""Flare point-source radiation check with synthetic, fail-closed criteria."""

import math

import numpy as np
import pytest

from digitalmodel.foam_system.sizing import Citation
from digitalmodel.technical_safety.criteria import (
    CitedValue,
    EditionCriteria,
    get_criteria,
)
from digitalmodel.technical_safety.flare import (
    FlareSource,
    RadiationLocation,
    point_source_flux_kw_m2,
    screen_flare_radiation,
)

BASIS = Citation("Synthetic scenario", "1", "assumed radiant fraction")
HELIDECK = "helideck_radiation_limit"


def criteria(limit=1.9, edition="test-A", keys=(HELIDECK,)):
    citation = Citation("Synthetic screening basis", edition, "arithmetic fixture")
    values = {
        k: CitedValue(value=limit, unit="kW/m2", citation=citation) for k in keys
    }
    return EditionCriteria(
        standard=citation.standard, edition=edition, status="project", values=values
    )


def source(**changes):
    args = dict(
        heat_release_kw=1.0e5, radiant_fraction=0.2, transmissivity=1.0, basis=BASIS
    )
    return FlareSource(**(args | changes))


def test_hand_case_point_source():
    # q = tau F Q / (4 pi D^2) = 1 * 0.2 * 1e5 / (4 pi 50^2) = 2e4 / 31415.93
    assert point_source_flux_kw_m2(source(), 50.0) == pytest.approx(0.636620, rel=1e-6)
    # D = 25 m: 2e4 / (4 pi 625) = 2.546479 kW/m2
    assert point_source_flux_kw_m2(source(), 25.0) == pytest.approx(2.546479, rel=1e-6)


def test_each_location_checked_against_its_limit():
    far = RadiationLocation("helideck far", 50.0, HELIDECK)
    near = RadiationLocation("helideck near", 25.0, HELIDECK)
    results = screen_flare_radiation(source(), (far, near), criteria())
    assert [r.location.name for r in results] == ["helideck far", "helideck near"]
    assert results[0].within_limit and not results[1].within_limit
    assert results[0].limit.value == 1.9
    assert results[1].utilisation == pytest.approx(2.546479 / 1.9, rel=1e-6)
    assert results[0].source.basis == BASIS


def test_exactly_at_limit_passes():
    # D at which q = 1.9: sqrt(2e4 / (4 pi 1.9)) = 28.9423 m
    d = math.sqrt(2.0e4 / (4.0 * math.pi * 1.9))
    (result,) = screen_flare_radiation(
        source(), (RadiationLocation("edge", d, HELIDECK),), criteria()
    )
    assert result.flux_kw_m2 == pytest.approx(1.9)
    assert result.within_limit


def test_transmissivity_scales_flux():
    assert point_source_flux_kw_m2(
        source(transmissivity=0.5), 50.0
    ) == pytest.approx(0.318310, rel=1e-6)


def test_numpy_scalars_accepted():
    s = source(heat_release_kw=np.int32(100000), radiant_fraction=np.float32(0.25))
    assert s.heat_release_kw == 1.0e5
    loc = RadiationLocation("deck", np.int64(50), HELIDECK)
    assert point_source_flux_kw_m2(s, loc.distance_m) == pytest.approx(0.795775, rel=1e-6)


@pytest.mark.parametrize(
    "changes",
    [
        dict(heat_release_kw=0.0),
        dict(heat_release_kw=-1.0),
        dict(heat_release_kw=math.nan),
        dict(heat_release_kw=math.inf),
        dict(heat_release_kw=True),
        dict(heat_release_kw=np.bool_(True)),
        dict(heat_release_kw=None),
        dict(heat_release_kw="1e5"),
        dict(heat_release_kw=1e5 + 0j),
        dict(radiant_fraction=0.0),
        dict(radiant_fraction=1.1),
        dict(radiant_fraction=math.nan),
        dict(transmissivity=0.0),
        dict(transmissivity=1.01),
        dict(transmissivity=None),
        dict(basis=None),
        dict(basis="API RP 521"),
    ],
)
def test_invalid_source_refused(changes):
    with pytest.raises((TypeError, ValueError)):
        source(**changes)


@pytest.mark.parametrize(
    "args",
    [
        ("deck", 0.0, HELIDECK),
        ("deck", -5.0, HELIDECK),
        ("deck", math.nan, HELIDECK),
        ("deck", True, HELIDECK),
        ("deck", None, HELIDECK),
        ("deck", np.ma.masked, HELIDECK),
        ("deck", "50", HELIDECK),
        ("", 50.0, HELIDECK),
        (None, 50.0, HELIDECK),
        ("deck", 50.0, "jet_peak"),
        ("deck", 50.0, None),
    ],
)
def test_invalid_location_refused(args):
    with pytest.raises((TypeError, ValueError)):
        RadiationLocation(*args)


def test_empty_or_wrong_location_list_refused():
    with pytest.raises(ValueError, match="location"):
        screen_flare_radiation(source(), (), criteria())
    with pytest.raises(TypeError):
        screen_flare_radiation(source(), ("deck",), criteria())


def test_missing_criterion_refused():
    loc = RadiationLocation("deck", 50.0, HELIDECK)
    with pytest.raises(ValueError, match=HELIDECK):
        screen_flare_radiation(source(), (loc,), criteria(keys=("jet_peak",)))


def test_switching_edition_changes_limit():
    loc = (RadiationLocation("deck", 50.0, HELIDECK),)
    (strict,) = screen_flare_radiation(source(), loc, criteria(0.5, "test-B"))
    assert not strict.within_limit
    assert strict.limit.citation.edition == "test-B"


def test_historical_criteria_require_opt_in():
    historical = get_criteria("s_dp_001_1996_rev2")
    loc = (RadiationLocation("deck", 50.0, HELIDECK),)
    with pytest.raises(ValueError, match="superseded"):
        screen_flare_radiation(source(), loc, historical)
    (result,) = screen_flare_radiation(
        source(), loc, historical, allow_test_criteria=True
    )
    assert result.limit.value == 1.9
    assert result.limit.unit == "kW/m2"


def test_extreme_distances_give_a_result_not_a_crash():
    # D**2 underflows to 0 below about 1.5e-162 m and overflows above about
    # 1.34e154 m; dividing by D twice avoids both. 2e4 / (4 pi) = 1591.549 kW.
    near = point_source_flux_kw_m2(source(), 1.0e-170)
    assert near == math.inf
    (result,) = screen_flare_radiation(
        source(), (RadiationLocation("at tip", 1.0e-170, HELIDECK),), criteria()
    )
    assert not result.within_limit
    far = point_source_flux_kw_m2(source(), 1.0e160)
    assert 0.0 < far < 1.0e-300
    assert far == pytest.approx(2.0e4 / (4.0 * math.pi) * 1.0e-320, rel=1e-3)


def test_numpy_integer_distance_accepted():
    for d in (np.int32(50), np.int64(50), np.float32(50.0)):
        assert point_source_flux_kw_m2(source(), d) == pytest.approx(0.636620, rel=1e-6)


def test_none_source_or_criteria_raise_type_error():
    loc = (RadiationLocation("deck", 50.0, HELIDECK),)
    with pytest.raises(TypeError, match="FlareSource"):
        point_source_flux_kw_m2(None, 50.0)
    with pytest.raises(TypeError, match="EditionCriteria"):
        screen_flare_radiation(source(), loc, None)


def test_array_limit_key_refused_at_construction():
    with pytest.raises(ValueError, match="limit_key"):
        RadiationLocation("deck", 50.0, np.array([HELIDECK]))
    assert RadiationLocation("deck", 50.0, np.str_(HELIDECK)).limit_key == HELIDECK
