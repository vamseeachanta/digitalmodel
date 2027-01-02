"""Value checks for the buoyancy-supported riser tether reaction (issue 3950, first slice).

Expected values are recomputed here with ``math`` from the first equilibrium
condition (OpenStax University Physics Volume 1, 2016, section 12.1, equations
12.2 and 12.3); none is read back from the module under test.

Generic assumed inputs, kN converted to N: net uplift 4000 kN; four SCR hang-off
loads on the buoy of (+200, -500) kN each; two jumper loads of (-300, -100) kN
each. Positive x points to the SCR side, positive z upward.
"""

from __future__ import annotations

import math

import pytest

from digitalmodel.subsea.riser.buoyancy_supported_riser import (
    AttachmentLoad,
    net_uplift_from_volume,
    screen_tether_cases,
    tether_reaction,
    uplift_sensitivity,
)

KN = 1000.0
UPLIFT = 4000 * KN
LOADS = [AttachmentLoad(f"SCR{i}", 200 * KN, -500 * KN) for i in range(1, 5)] + [
    AttachmentLoad(f"J{i}", -300 * KN, -100 * KN) for i in range(1, 3)
]


def _hand(uplift: float, fx: list[float], fz: list[float]) -> tuple[float, float]:
    """Tether tension (N) and inclination from vertical (deg) by hand."""
    rx = -sum(fx)
    rz = uplift + sum(fz)
    return math.hypot(rx, rz), math.degrees(math.atan(abs(rx) / rz))


def test_intact_reaction_matches_the_hand_balance():
    result = tether_reaction(UPLIFT, LOADS)
    assert result.sum_fx_n == pytest.approx(200 * KN, rel=1e-12)
    assert result.sum_fz_n == pytest.approx(-2200 * KN, rel=1e-12)
    assert result.tether_fx_n == pytest.approx(-200 * KN, rel=1e-12)
    assert result.tether_fz_n == pytest.approx(-1800 * KN, rel=1e-12)
    # sqrt(200^2 + 1800^2) kN = 1811.077 kN; atan(200/1800) = 6.340 deg
    assert result.tension_n == pytest.approx(math.sqrt(3_280_000) * KN, rel=1e-12)
    assert result.tension_n == pytest.approx(1811.077 * KN, abs=0.5)
    assert result.inclination_deg == pytest.approx(
        math.degrees(math.atan(1 / 9)), rel=1e-12
    )
    assert result.inclination_deg == pytest.approx(6.340, abs=5e-4)
    assert result.tension_ratio == pytest.approx(math.sqrt(3_280_000) / 4000, rel=1e-12)
    assert not result.slack


def test_force_polygon_closes_by_an_independent_sum():
    result = tether_reaction(UPLIFT, LOADS)
    fx = sum(load.fx_n for load in LOADS) + result.tether_fx_n
    fz = UPLIFT + sum(load.fz_n for load in LOADS) + result.tether_fz_n
    scale = UPLIFT + sum(abs(load.fx_n) + abs(load.fz_n) for load in LOADS)
    assert math.hypot(fx, fz) / scale <= 1e-9
    assert result.closure_residual <= 1e-9


def test_net_uplift_from_displaced_volume_and_mass():
    # Assumed: 600 m3 displaced, 200 000 kg buoy, seawater 1025 kg/m3, g = 9.80665 m/s2.
    expected = (600 * 1025 - 200_000) * 9.80665
    assert net_uplift_from_volume(600, 200_000, 1025, 9.80665) == pytest.approx(
        expected, rel=1e-12
    )
    assert expected == pytest.approx(4_069_759.75, rel=1e-12)
    with pytest.raises(ValueError, match="net uplift"):
        net_uplift_from_volume(100, 200_000, 1025, 9.80665)


def test_slack_tether_is_reported_without_a_tension_value():
    result = tether_reaction(
        2000 * KN, LOADS
    )  # uplift below the 2200 kN downward riser load
    assert result.slack
    # Balancing this load would require 200 kN upward. A slack tether cannot push.
    assert result.uplift_n + result.sum_fz_n == pytest.approx(-200 * KN, rel=1e-12)
    assert result.tether_fz_n == result.tether_fx_n == 0
    assert result.closure_residual > 0
    assert result.tension_n is None and result.inclination_deg is None
    cases = screen_tether_cases(
        2000 * KN, LOADS, min_tension_ratio=0.2, max_inclination_deg=10
    )
    assert cases[0]["tension_status"] == "fail"
    assert cases[0]["inclination_status"] == "not established"


def test_intact_and_one_removed_cases_against_supplied_limits():
    cases = screen_tether_cases(
        UPLIFT, LOADS, min_tension_ratio=0.40, max_inclination_deg=10.0
    )
    assert [c["case"] for c in cases] == ["intact"] + [
        f"{load.name} removed" for load in LOADS
    ]
    intact = cases[0]
    assert intact["tension_status"] == "pass" and intact["inclination_status"] == "pass"
    # SCR1 removed: sum Fx = 0, sum Fz = -1700 kN -> vertical tether, 2300 kN.
    scr = cases[1]
    assert scr["tension_n"] == pytest.approx(2300 * KN, rel=1e-12)
    assert scr["inclination_deg"] == pytest.approx(0.0, abs=1e-12)
    # J1 removed: sum Fx = +500 kN, sum Fz = -2100 kN -> 14.744 deg exceeds 10 deg.
    jumper = cases[5]
    tension, inclination = _hand(
        UPLIFT, [200 * KN] * 4 + [-300 * KN], [-500 * KN] * 4 + [-100 * KN]
    )
    assert jumper["tension_n"] == pytest.approx(tension, rel=1e-12)
    assert jumper["inclination_deg"] == pytest.approx(inclination, rel=1e-12)
    assert jumper["inclination_deg"] == pytest.approx(14.744, abs=5e-4)
    assert jumper["inclination_status"] == "fail"
    assert jumper["tension_ratio"] == pytest.approx(tension / UPLIFT, rel=1e-12)
    assert jumper["tension_status"] == "pass"
    assert all(c["closure_residual"] <= 1e-9 for c in cases)


def test_uplift_sensitivity_reports_percentage_change_against_base():
    rows = uplift_sensitivity(UPLIFT, LOADS, fraction=0.10)
    assert [row["uplift_factor"] for row in rows] == [0.9, 1.0, 1.1]
    fx = [load.fx_n for load in LOADS]
    fz = [load.fz_n for load in LOADS]
    base_t, base_i = _hand(UPLIFT, fx, fz)
    for row in rows:
        t, i = _hand(UPLIFT * row["uplift_factor"], fx, fz)
        assert row["tension_n"] == pytest.approx(t, rel=1e-12)
        assert row["tension_change_percent"] == pytest.approx(
            100 * (t / base_t - 1), abs=1e-9
        )
        assert row["inclination_change_percent"] == pytest.approx(
            100 * (i / base_i - 1), abs=1e-9
        )
    assert rows[1]["tension_change_percent"] == 0.0
    # +10 % uplift: Rz = 2200 kN, tension sqrt(200^2 + 2200^2) = 2209.072 kN, +21.977 %.
    assert rows[2]["tension_n"] == pytest.approx(2209.072 * KN, abs=0.5)
    assert rows[2]["tension_change_percent"] == pytest.approx(21.977, abs=5e-3)
    assert (
        rows[0]["inclination_change_percent"]
        > 0
        > rows[2]["inclination_change_percent"]
    )


@pytest.mark.parametrize(
    "uplift,loads,match",
    [
        (0.0, LOADS, "uplift"),
        (math.inf, LOADS, "uplift"),
        (UPLIFT, [AttachmentLoad("A", 1.0, math.nan)], "finite"),
        (
            UPLIFT,
            [AttachmentLoad("A", 1.0, -1.0), AttachmentLoad("A", 1.0, -1.0)],
            "unique",
        ),
    ],
)
def test_invalid_inputs_are_rejected(uplift, loads, match):
    with pytest.raises(ValueError, match=match):
        tether_reaction(uplift, loads)


@pytest.mark.parametrize(
    "volume,mass,density,gravity",
    [
        (100, 200_000, 1025, -9.80665),  # (rho V - m) < 0 and g < 0 gave +956 kN
        (-600, -1_000_000, 1025, 9.80665),  # negative V and m gave +3776 kN
        (600, 200_000, -1025, -9.80665),
        (600, -1.0, 1025, 9.80665),
        (math.nan, 200_000, 1025, 9.80665),
    ],
)
def test_net_uplift_rejects_nonphysical_inputs(volume, mass, density, gravity):
    with pytest.raises(ValueError, match="must be"):
        net_uplift_from_volume(volume, mass, density, gravity)


def test_one_shot_iterator_of_loads_gives_the_same_results_as_a_list():
    # A generator was consumed by the name check, so the loads summed to zero and
    # the tether was reported vertical at T = U = 4000 kN instead of 1811.077 kN.
    result = tether_reaction(UPLIFT, (load for load in LOADS))
    assert result.tension_n == pytest.approx(math.sqrt(3_280_000) * KN, rel=1e-12)
    cases = screen_tether_cases(
        UPLIFT, iter(LOADS), min_tension_ratio=0.40, max_inclination_deg=10.0
    )
    assert len(cases) == 1 + len(LOADS)
    assert cases[5]["inclination_deg"] == pytest.approx(14.744, abs=5e-4)
    rows = uplift_sensitivity(UPLIFT, iter(LOADS), fraction=0.10)
    assert rows[2]["tension_n"] == pytest.approx(2209.072 * KN, abs=0.5)


@pytest.mark.parametrize("ratio,angle", [(0.0, 10.0), (0.5, 0.0), (0.5, 90.0)])
def test_invalid_limits_are_rejected(ratio, angle):
    with pytest.raises(ValueError, match="limit"):
        screen_tether_cases(
            UPLIFT, LOADS, min_tension_ratio=ratio, max_inclination_deg=angle
        )
