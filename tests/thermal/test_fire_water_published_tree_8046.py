"""Pressure path of the fire water demand screen against a published worked example (#8046 item 5).

Source: AXA XL Risk Consulting, Property Risk Consulting Guidelines
PRC.12.1.1.1 "Sprinkler System Hydraulics" (copyright 2020), "Sample Tree
Calculations", pp. 5-11, and Table 1 "Calculation Without Velocity Pressure".
Six K 5.6 heads at 100 ft2 each, density 0.20 gpm/ft2, C = 120, 1 in.
(1.049 in ID) branch lines, a 1 ft 1.25 in. (1.38 in ID) riser nipple, then
1.25 in. and 2 in. (2.067 in ID) mains. The printed demand is 132.7 gpm at
27.61 psi.

The text gives the riser-nipple tee as 5 ft but prints 1.78 psi, which is
6 ft x 0.296 psi/ft; Table 1 lists that tee as 6 ft. The tests use Table 1.

The screen itself carries the whole design-area flow over one path (an upper
bound), so it cannot rebuild a tree. These tests check the pieces it is made
of, the remote sprinkler pressure ``(q / K)^2``, the Hazen-Williams loss and
the 0.433 psi/ft elevation term, against every printed node of the example.
"""

import math

import pytest

from digitalmodel.thermal.fire_water_demand_screen import (
    PSI_PER_FT_WATER,
    fire_water_demand_screen,
    hazen_williams_psi_per_ft,
)

K = 5.6
C = 120.0
D1, D125, D2 = 1.049, 1.38, 2.067
PSI = 0.005  # printed to 0.01 psi
GPM = 0.05  # printed to 0.1 gpm


def _hw(q, d):
    return hazen_williams_psi_per_ft(q, C, d)


def test_end_sprinkler_pressure_from_the_screen_matches_published():
    # Ordinary Hazard Group 2 design point is 0.20 gpm/ft2, the example density.
    r = fire_water_demand_screen("ordinary_2", sprinkler_k=K, sprinkler_coverage_ft2=100)
    assert r["end_sprinkler_flow_gpm"] == pytest.approx(20.0)
    assert r["end_sprinkler_pressure_psi"] == pytest.approx(12.76, abs=PSI)


@pytest.mark.parametrize(
    "q, d, printed",
    [(20.0, D1, 0.130), (41.0, D1, 0.491), (64.2, D125, 0.296), (132.7, D2, 0.159)],
)
def test_hazen_williams_matches_table_1_friction(q, d, printed):
    assert _hw(q, d) == pytest.approx(printed, abs=0.0005)


def test_elevation_factor_matches_published():
    assert PSI_PER_FT_WATER == pytest.approx(0.433)


def test_tree_calculation_reproduces_table_1_nodes():
    p1 = fire_water_demand_screen("ordinary_2", sprinkler_k=K, sprinkler_coverage_ft2=100)[
        "end_sprinkler_pressure_psi"
    ]
    q1 = 20.0
    # Head 1 to head 2, 10 ft of 1 in.
    p2 = p1 + 10.0 * _hw(q1, D1)
    q2 = K * math.sqrt(p2)
    assert p2 == pytest.approx(14.06, abs=PSI)
    assert q2 == pytest.approx(21.0, abs=GPM)
    qa = q1 + q2
    # 5 ft of 1 in. then the 1 in. tee (5 ft) to point AT.
    p_branch = p2 + 5.0 * _hw(qa, D1)
    assert p_branch == pytest.approx(16.51, abs=PSI)
    p_at = p_branch + 5.0 * _hw(qa, D1)
    assert p_at == pytest.approx(18.97, abs=PSI)
    # Head 3 side: 5 ft of 1 in. and a 5 ft tee at 20 gpm, then balanced.
    p3 = p1 + 10.0 * _hw(20.0, D1)
    assert p3 == pytest.approx(14.06, abs=PSI)
    q3 = 20.0 * math.sqrt(p_at / p3)
    assert q3 == pytest.approx(23.23, abs=PSI)
    q_at = qa + q3
    assert q_at == pytest.approx(64.23, abs=PSI)
    # Riser nipple: 1 ft of 1.25 in. falling 1 ft, then the 6 ft 1.25 in. tee.
    p_nipple = p_at + 1.0 * _hw(q_at, D125) + 1.0 * PSI_PER_FT_WATER
    assert p_nipple == pytest.approx(19.70, abs=PSI)
    p_a = p_nipple + 6.0 * _hw(q_at, D125)
    assert p_a == pytest.approx(21.47, abs=PSI)
    # A to B, 10 ft of 1.25 in.; the second line meets B at A's demand.
    p_b = p_a + 10.0 * _hw(q_at, D125)
    assert p_b == pytest.approx(24.44, abs=PSI)
    q_second = q_at / math.sqrt(p_a) * math.sqrt(p_b)
    assert q_second == pytest.approx(68.5, abs=GPM)
    q_total = q_at + q_second
    assert q_total == pytest.approx(132.7, abs=GPM)
    # 20 ft of 2 in. to the end of the calculation.
    p_end = p_b + 20.0 * _hw(q_total, D2)
    assert p_end == pytest.approx(27.61, abs=PSI)
