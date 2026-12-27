"""Public worked examples and boundary checks for ABS steel barge strength."""

import math

import pytest

from digitalmodel.naval_architecture.barge_longitudinal_strength import (
    BargeDimensions,
    abs_barge_requirements,
    check_barge_strength,
)
from digitalmodel.naval_architecture.hull_girder_screening import (
    LoadStrip,
    SectionElement,
    still_water_from_strips,
)


def test_mcmurdo_abs_standard_strength():
    """Glosten, Longitudinal Hull Girder Strength Report 887-B399-06,
    9 June 2023, Appendix A, pp. A-1 to A-4, sections 3.1 and 5.
    https://govtribe.com/file/government-file/887-b399-06-longitudinal-hull-girder-strength-report-rev-signed-dot-pdf

    Compare the unreduced ABS standard before the report's high-strength
    steel adjustment. Allow for rounded Cb and US vs metric rule constants.
    """
    ft, inch = 0.3048, 0.0254
    barge = BargeDimensions(314.88 * ft, 100 * ft, 18 * ft, 0.564)
    rule = abs_barge_requirements(barge, 30_946 * 9.964016 * ft)
    assert rule.c1 == pytest.approx(7.836, abs=0.0005)
    assert rule.k == 1.0
    assert rule.required_sm_m3 / (inch**2 * ft) == pytest.approx(14_140, rel=1e-4)
    assert rule.required_inertia_m4 / (inch**2 * ft**2) == pytest.approx(
        133_575, rel=1e-4
    )
    # Synthetic section and balanced loading isolate the reference dimensions;
    # they do not reconstruct the reference structure or loading envelope.
    breadth, depth = barge.breadth_m, barge.depth_m
    section = [
        SectionElement.horizontal("bottom", breadth, 0.05, 0),
        SectionElement.horizontal("deck", breadth, 0.05, depth),
        SectionElement.vertical("sides combined", depth, 0.10, depth / 2),
    ]
    result = check_barge_strength(
        barge, section, {"balanced": [LoadStrip(barge.rule_length_m, 1, 1)]}
    )
    assert result.utilisation < 1
    assert result.special_consideration is True


def test_four_hold_barge():
    """Barrass & Derrett, Ship Stability for Masters and Mates, 6th ed.,
    pp. 439-441, Fig. 51.3. Convert the plotted sign to hogging positive.
    """
    strips = [
        LoadStrip(end, 352 / 32 + cargo / 8, 38)
        for end, cargo in zip((8, 16, 24, 32), (176, 272, 224, 192))
    ]
    sw = still_water_from_strips(strips)
    assert sw.displacement_t == 1216
    assert sw.max_shear_t == -40
    assert sw.x_max_sagging_m == pytest.approx(13 + 5 / 7)
    assert sw.max_sagging_t_m == pytest.approx(-274.3, abs=0.05)
    moments = dict(zip(sw.x_m, sw.bending_moment_t_m))
    for x, bm in [(0, 0), (8, -160), (16, -256), (24, -96), (32, 0)]:
        assert moments[x] == pytest.approx(bm)
    assert sw.closure_ok and not sw.closure_correction_applied


@pytest.mark.parametrize(
    "length, c1",
    [
        (30, 4.11),
        (45, 4.115325),
        (60, 4.3668),
        (95, 7.81484668),
        (300, 10.75),
        (325, 10.75),
        (350, 10.75),
        (500, 9.75),
    ],
)
def test_abs_3_2_1_metric_length_branches(length, c1):
    """ABS Rules for Building and Classing Steel Barges, January 2024,
    Part 3, Chapter 2, Section 1, 3.1 "Strength Standard", printed p. 24
    (PDF p. 29): both the below-45 m and 45-to-below-95 m branches.
    https://ww2.eagle.org/content/dam/eagle/rules-and-guides/current/special_service/10-rules-for-building-and-classing-steel-barges-2024/10-barge-rules-jan24.pdf#page=29
    """
    rule = abs_barge_requirements(BargeDimensions(length, 10, 4, 1), 0)
    assert rule.c1 == pytest.approx(c1)
    assert rule.k == 1
    assert rule.required_sm_m3 == pytest.approx(c1 * length**2 * 17e-6)


BARGE = BargeDimensions(40, 10, 4, 1)
SECTION = [
    SectionElement.horizontal("bottom", 10, 0.02, 0),
    SectionElement.horizontal("deck", 10, 0.01, 4),
    SectionElement.vertical("sides combined", 4, 0.02, 2),
    SectionElement("bottom longitudinals", z_m=0.2, area_m2=0.02, i_self_m4=0.0001),
]


@pytest.mark.parametrize("sign", [-1, 1])
def test_governing_load_and_asymmetric_section(sign):
    # Uniform buoyancy with a net +/-16 t/m over the outer quarters.
    cases = {
        "ballast": [LoadStrip(40, 10, 10)],
        "loaded": [
            LoadStrip(10, 16 + sign * 16, 16),
            LoadStrip(30, 16 - sign * 16, 16),
            LoadStrip(40, 16 + sign * 16, 16),
        ],
    }
    result = check_barge_strength(BARGE, SECTION, cases)
    assert result.governing_condition == "loaded"
    assert result.conditions["loaded"].max_hogging_t_m == max(sign * 1600, 0)
    assert result.rule.ms_kn_m == pytest.approx(15_696)
    # ABS 3-2-1/3.1, SMb = 1117.92 cm² m, fp = 17.5 kN/cm².
    required = (0.629 * 1117.92 + 15_696 / 17.5) / 10_000
    assert result.rule.required_sm_m3 == pytest.approx(required)
    assert result.rule.k == pytest.approx(required / 0.111792)

    # Independent second moment about baseline, then shift to centroid.
    z = 0.564 / 0.4
    inertia = (
        10 * (0.02**3 + 0.01**3) / 12
        + 0.1 * 4**2
        + 0.02 * 4**3 / 3
        + 0.0001
        + 0.02 * 0.2**2
        - 0.4 * z**2
    )
    assert result.section.area_m2 == pytest.approx(0.4)
    assert result.section.neutral_axis_m == pytest.approx(z)
    assert result.section.inertia_m4 == pytest.approx(inertia)
    assert result.deck_utilisation == pytest.approx(required * (4 - z) / inertia)
    assert result.bottom_utilisation == pytest.approx(required * z / inertia)
    assert result.inertia_utilisation == pytest.approx(required * 1.2 / inertia)
    assert result.utilisation == result.deck_utilisation < 1


@pytest.mark.parametrize(
    "breadth, expected",
    [(10, False), (16, False), (16.004, True), (22.4, True)],
)
def test_breadth_depth_special_consideration(breadth, expected):
    barge = BargeDimensions(40, breadth, 4, 1)
    result = check_barge_strength(barge, SECTION, {"balanced": [LoadStrip(40, 1, 1)]})
    assert result.utilisation < 1
    assert result.special_consideration is expected


def test_inertia_can_govern():
    barge = BargeDimensions(100, 10, 4, 1)
    result = check_barge_strength(barge, SECTION, {"light": [LoadStrip(105, 1, 1)]})
    assert result.utilisation == result.inertia_utilisation > 1


def test_truncated_condition_cannot_represent_whole_hull():
    with pytest.raises(ValueError, match="ballast"):
        check_barge_strength(BARGE, SECTION, {"ballast": [LoadStrip(20, 1, 1)]})


@pytest.mark.parametrize("moment", [-1, math.inf, math.nan])
def test_invalid_still_water_magnitude(moment):
    with pytest.raises(ValueError):
        abs_barge_requirements(BARGE, moment)


@pytest.mark.parametrize(
    "loads",
    [
        [],
        [LoadStrip(40, 0, 0)],
        [LoadStrip(40, 1, 2)],  # net force
        [LoadStrip(20, 1, 2), LoadStrip(40, 3, 2)],  # net moment only
        [LoadStrip(20, 1, 1), LoadStrip(20, 1, 1)],
        [LoadStrip(40, -1, -1)],
        [LoadStrip(math.nan, 1, 1)],
        [LoadStrip(40, math.inf, 1)],
    ],
)
def test_invalid_distribution(loads):
    with pytest.raises(ValueError):
        still_water_from_strips(loads)


@pytest.mark.parametrize(
    "dimensions",
    [
        (29, 10, 4, 1),
        (501, 10, 4, 1),
        (40, 0, 4, 1),
        (40, 10, math.nan, 1),
        (40, 10, 4, 0),
    ],
)
def test_invalid_dimensions(dimensions):
    with pytest.raises(ValueError):
        abs_barge_requirements(BargeDimensions(*dimensions), 0)


def test_missing_conditions_and_invalid_elements():
    with pytest.raises(ValueError):
        check_barge_strength(BARGE, SECTION, {})
    for row in [
        ("bad area", 1, -0.01),
        ("bad I", 1, 1, -0.01),
        ("bad z", math.nan, 1),
    ]:
        # The element itself now refuses these values (#3285, H15).
        with pytest.raises(ValueError, match=row[0]):
            SectionElement(*row)


def test_long_barge_integer_square():
    import numpy as np

    # ABS 2024 3-2-1/3.1, C1 = 10.497018 and K = 1.
    rule = abs_barge_requirements(BargeDimensions(np.int16(260), 60, 16, .9), 0)
    assert rule.required_sm_m3 == pytest.approx(68.12145)
