"""New midbody section of a lengthened hull against hand-worked values (#5868).

Comparator class: closed-form. The box girder below is worked by hand:
deck and bottom 30 m x 0.020 m at z 20 m and 0 m, two sides 20 m x 0.015 m
at z 10 m. Area 1.8 m^2, neutral axis 18 / 1.8 = 10 m,
I = 2 (0.6 * 10^2 + 30 * 0.02^3 / 12) + 2 (0.015 * 20^3 / 12) = 140.00004 m^4,
Z deck = Z keel = I / 10 = 14.000004 m^3.
UR S11 at L 200 m, B 30 m, Cb 0.80: C 9.75, C L^2 B = 11 700 000,
M_hog 0.19 * 11.7e6 * 0.8 = 1 778 400 kN.m, M_sag 0.11 * 11.7e6 * 1.5
= 1 930 500 kN.m.
"""

import math

import numpy as np
import pytest

from digitalmodel.naval_architecture.hull_girder_screening import SectionElement
from digitalmodel.naval_architecture.lengthened_hull import midbody_section_check

I_BOX = 140.00004
Z_BOX = I_BOX / 10.0


def _box():
    return [
        SectionElement.horizontal("deck", 30.0, 0.020, 20.0),
        SectionElement.horizontal("bottom", 30.0, 0.020, 0.0),
        SectionElement.vertical("side p", 20.0, 0.015, 10.0),
        SectionElement.vertical("side s", 20.0, 0.015, 10.0),
    ]


def _check(**kw):
    args = dict(elements=_box(), depth_m=20.0, length_m=200.0, beam_m=30.0,
                block_coefficient=0.80, still_water_hogging_kn_m=1.0e6,
                still_water_sagging_kn_m=5.0e5, yield_mpa=355.0)
    args.update(kw)
    return midbody_section_check(**args)


def test_box_midbody_section_and_lengthened_wave_moment():
    r = _check()
    assert r.area_m2 == pytest.approx(1.8, rel=1e-12)
    assert r.neutral_axis_m == pytest.approx(10.0, rel=1e-12)
    assert r.inertia_m4 == pytest.approx(I_BOX, rel=1e-12)
    assert r.sm_deck_m3 == pytest.approx(Z_BOX, rel=1e-12)
    assert r.sm_keel_m3 == pytest.approx(Z_BOX, rel=1e-12)
    assert r.wave.hogging_kn_m == pytest.approx(1778400.0, rel=1e-12)
    assert r.wave.sagging_kn_m == pytest.approx(-1930500.0, rel=1e-12)
    rows = {(c.location, c.condition): c for c in r.checks}
    assert set(rows) == {("deck", "hogging"), ("keel", "hogging"),
                         ("deck", "sagging"), ("keel", "sagging")}
    # Hog 1e6 + 1 778 400 = 2 778 400 kN.m; 2 778 400 / (14.000004 * 1e3)
    # = 198.457 MPa against 175 / 0.72 = 243.056 MPa for AH36.
    hog = rows[("deck", "hogging")]
    assert hog.moment_kn_m == pytest.approx(2778400.0, rel=1e-12)
    assert hog.check.stress_mpa == pytest.approx(2778400.0 / Z_BOX / 1e3, rel=1e-12)
    assert hog.check.permissible_mpa == pytest.approx(175.0 / 0.72, rel=1e-12)
    # Sag 5e5 + 1 930 500 = 2 430 500 kN.m.
    assert rows[("keel", "sagging")].moment_kn_m == pytest.approx(2430500.0, rel=1e-12)
    assert r.passes is True


def test_coaming_requires_above_deck_geometry():
    # UR S5 effective distance (22 - 9.681818) * (0.9 + 0.2 * 8/30)
    # gives 248.982 MPa > 175/0.72 MPa. The centroid alone gives 239.968.
    elements = _box()[1:]
    for side in ("port", "stbd"):
        elements.extend([
            SectionElement.horizontal(side + " deck", 7, 0.030, 20),
            SectionElement.vertical(side + " bulkhead", 20, 0.012, 10),
            SectionElement.vertical(side + " coaming", 2, 0.025, 21),
        ])
    with pytest.raises(ValueError, match="above.*deck"):
        _check(elements=elements, still_water_hogging_kn_m=1_400_000)


@pytest.mark.parametrize("grade", [460, 500])
def test_unsupported_s11_material_factor(grade):
    # 269.886 MPa would pass with k=0.62, outside UR S4 Rev.4.
    with pytest.raises(ValueError, match="yield_mpa"):
        _check(yield_mpa=grade, still_water_hogging_kn_m=2_000_000)


def test_moment_exactly_at_permissible_passes_and_just_above_fails():
    # Mild steel: 175 MPa * Z * 1e3 = total hogging moment at the limit.
    at_limit = 175.0 * Z_BOX * 1e3 - 1778400.0
    assert _check(yield_mpa=235.0, still_water_hogging_kn_m=at_limit).passes is True
    over = at_limit + 1.0e-6 * 175.0 * Z_BOX * 1e3
    assert _check(yield_mpa=235.0, still_water_hogging_kn_m=over).passes is False


def test_rule_length_edges_and_block_coefficient_edge():
    assert _check(length_m=90.0).wave.length_applicable is True
    assert _check(length_m=500.0).wave.length_applicable is True
    # Cb 1.0: M_hog = 0.19 * 11.7e6 * 1.0 = 2 223 000 kN.m.
    assert _check(block_coefficient=1.0).wave.hogging_kn_m == pytest.approx(2223000.0)
    for bad in (89.999, 500.001):
        with pytest.raises(ValueError, match="length_m"):
            _check(length_m=bad)


def test_numpy_integer_inputs_match_floats():
    r = _check(length_m=np.int32(200), beam_m=np.int64(30), depth_m=np.int32(20),
               yield_mpa=np.int32(355))
    assert r.checks == _check().checks


@pytest.mark.parametrize("name", [
    "depth_m", "length_m", "beam_m", "block_coefficient",
    "still_water_hogging_kn_m", "still_water_sagging_kn_m", "yield_mpa"])
@pytest.mark.parametrize("bad", [
    True, np.bool_(True), math.nan, math.inf, None, "200", 1 + 2j,
    np.ma.masked, -1.0])
def test_bad_scalar_inputs_are_refused(name, bad):
    if isinstance(bad, float) and bad == -1.0 and name == "length_m":
        bad = -200.0
    with pytest.raises((TypeError, ValueError), match=name):
        _check(**{name: bad})


@pytest.mark.parametrize("bad", [
    [], None, "deck", [object()], [SectionElement("x", True, 1.0)],
    [SectionElement("x", 1.0, np.bool_(True))]])
def test_bad_elements_are_refused(bad):
    with pytest.raises((TypeError, ValueError), match="element"):
        _check(elements=bad)


def test_negative_block_coefficient_and_above_one_refused():
    for bad in (0.0, 1.000001):
        with pytest.raises(ValueError, match="block_coefficient"):
            _check(block_coefficient=bad)
