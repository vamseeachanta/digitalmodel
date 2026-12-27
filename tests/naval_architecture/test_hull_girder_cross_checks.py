"""Generic midship section checked against an independent in-house calculation.

American Bureau of Shipping (2022), Rules for Building and Classing Marine
Vessels, 3-2-1/9.5.1 (deck and bottom section moduli) and 3-2-1/3.3.1-3.3.2
(still-water case layout). The section uses the extreme plate centroids as
reference lines. The loading limits are synthetic screening inputs.
"""

from math import sqrt

import numpy as np
import pytest

from digitalmodel.naval_architecture import hull_girder_screening as screening
from digitalmodel.naval_architecture import hull_girder_smith as smith
from digitalmodel.naval_architecture import hull_girder_strength as strength

# Hand totals for one side of a 16 m wide box, with dimensions in mm.
# count   width   height   centroid above bottom plate centre
#     1    8000       20       0
#     1    8000       12    8016
#     1      14     8000    4010
#     3      10      400     210
# Sum n*b*h times 1, z and z^2 separately, then sum n*b*h^3/12.
HALF_AREA_M2 = 0.380
HALF_FIRST_M3 = 1.221176
HALF_SECOND_M4 = 7.970100976
HALF_LOCAL_M4 = 0.5974998186666667
DEPTH_M = 8.016

NA_M = HALF_FIRST_M3 / HALF_AREA_M2
LUMPED_I_M4 = 2 * (HALF_SECOND_M4 - HALF_AREA_M2 * NA_M**2)
I_M4 = LUMPED_I_M4 + 2 * HALF_LOCAL_M4
# The heavier bottom puts the neutral axis below half depth, so deck governs.
SM_MIN_M3 = I_M4 / (DEPTH_M - NA_M)


@pytest.fixture
def section():
    """Full section in metres, with an 8 m clear side between the plates."""
    plate = screening.SectionElement
    return [
        plate.horizontal("bottom", 16.0, 0.020, 0.0),
        plate.horizontal("deck", 16.0, 0.012, DEPTH_M),
        plate.vertical("port", 8.0, 0.014, 4.010),
        plate.vertical("starboard", 8.0, 0.014, 4.010),
        *(plate.vertical(f"web {i}", 0.4, 0.010, 0.210) for i in range(6)),
    ]


def test_midship_item_table(section):
    """Compare the half-section baseline sums to the full centroidal sum."""
    props = screening.section_properties(section, depth_m=DEPTH_M)
    assert props["area_m2"] == pytest.approx(2 * HALF_AREA_M2, rel=1e-12)
    assert props["neutral_axis_m"] == pytest.approx(NA_M, rel=1e-12)
    assert props["inertia_m4"] == pytest.approx(I_M4, rel=1e-12)
    assert props["sm_keel_m3"] == pytest.approx(I_M4 / NA_M, rel=1e-12)
    assert props["sm_deck_m3"] == pytest.approx(SM_MIN_M3, rel=1e-12)


def test_smith_elastic_section(section):
    """Check the point-area modulus and recover full I from M = E I kappa."""
    lumped = [smith.hard_corner_element(p.area_m2, p.z_m, 235.0) for p in section]
    assert smith.section_centroid_m(lumped) == pytest.approx(NA_M, rel=1e-12)
    assert smith.section_modulus_m3(lumped) == pytest.approx(
        LUMPED_I_M4 / (DEPTH_M - NA_M), rel=1e-12
    )

    # Two equal areas at z +/- sqrt(I_local/A) preserve each plate's first
    # and second moments. Use the original reference lines for SMmin.
    elastic_modulus_mpa = 206_000.0
    points = [
        smith.hard_corner_element(
            p.area_m2 / 2,
            p.z_m + sign * sqrt(p.i_self_m4 / p.area_m2),
            235.0,
            youngs_modulus_mpa=elastic_modulus_mpa,
        )
        for p in section
        for sign in (-1, 1)
    ]
    result = smith.smith_ultimate(points, max_curvature=1e-4, num_steps=1)
    for step in (result.hogging_curve[-1], result.sagging_curve[-1]):
        assert step.neutral_axis_m == pytest.approx(NA_M, abs=1e-9)
        inertia = step.moment_kn_m / (1e3 * elastic_modulus_mpa * step.curvature)
        assert inertia == pytest.approx(I_M4, rel=1e-10)
        modulus = inertia / max(step.neutral_axis_m, DEPTH_M - step.neutral_axis_m)
        assert modulus == pytest.approx(SM_MIN_M3, rel=1e-9)


@pytest.mark.parametrize(
    "condition, sign, limit, status",
    [("hogging", 1, 15_000, "pass"), ("sagging", -1, 10_000, "fail")],
)
def test_still_water_case(section, condition, sign, limit, status):
    """Check a balanced 120 m hull against distinct hog and sag limits.

    For hogging, averaging adjacent net loads over each 20 m interval gives
    shear increments of 300, 0, -300, -300, 0, 300 tf. Each bending increment is
    SF_left * 20 + (2*q_left + q_right) * 400/6. Sagging reverses the load.
    """
    x = np.arange(0.0, 121.0, 20.0)
    buoyancy = np.array([40, 60, 80, 90, 80, 60, 40])
    weight = buoyancy + sign * np.array([20, 10, -10, -20, -10, 10, 20])
    case = screening.still_water_sf_bm(x, weight, buoyancy, closure_correction=False)
    assert case.displacement_t == pytest.approx(8200.0)
    assert case.lcg_m == pytest.approx(60.0)
    assert case.closure_ok
    assert case.shear_force_t == pytest.approx(
        sign * np.array([0, 300, 300, 0, -300, -300, 0])
    )
    assert case.bending_moment_t_m == pytest.approx(
        sign * np.array([0, 10000/3, 10000, 40000/3, 10000, 10000/3, 0])
    )

    permissible = screening.AllowableCurve(
        x_m=(0, 60, 120), positive=(5000, 15000, 5000), negative=(5000, 10000, 5000)
    )
    (mid,) = screening.utilization_at_frames(
        case,
        [("midship", 60.0)],
        allowable_sf=screening.AllowableCurve((0, 120), (1000, 1000), (1000, 1000)),
        allowable_bm=permissible,
    )
    assert mid.bending_allowable_t_m == limit
    assert mid.bending_utilization == pytest.approx((40000/3) / limit)
    assert mid.status == status

    props = screening.section_properties(section, depth_m=DEPTH_M)
    screens = screening.section_modulus_screen(
        case,
        props["sm_deck_m3"],
        props["sm_keel_m3"],
        yield_mpa=235.0,
        sm_source="scantlings",
    )
    deck = next(s for s in screens if s.location == "deck" and s.condition == condition)
    assert deck.moment_kn_m == pytest.approx(sign * (40000/3) * 9.81)
    assert deck.check.stress_mpa == pytest.approx(
        (40000/3) * 9.81 / (1000 * SM_MIN_M3), rel=1e-12
    )
    required = strength.required_section_modulus_m3(
        deck.moment_kn_m, deck.check.stress_mpa
    )
    assert required == pytest.approx(SM_MIN_M3, rel=1e-12)
