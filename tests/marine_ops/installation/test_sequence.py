"""Hand calculations for a synthetic lift. Scatter counts have no time order."""

import numpy as np
import pytest

from digitalmodel.marine_ops.installation.operability import weather_window_operability
from digitalmodel.marine_ops.installation.sequence import estimate_sequence

# Assumed productive hours, chosen to make the fractions exact.
WORK = {"Approach": 1.5, "Crane deployment": 0.75, "Lowering": 3, "Touchdown": 0.75}


def test_weighted_duration_and_standby(wave_limit_case):
    # Two observations at 6 s and one at 8 s pass. Each 3 h worked
    # therefore consumes 4 h in the proportional planning model.
    plan = estimate_sequence(
        WORK,
        weather_pct=weather_window_operability(*wave_limit_case),
        dynamic_load_te=64,
        capacity_te=100,
    )
    assert plan.weather_pct == plan.available_pct == 75
    assert [p.name for p in plan.phases] == list(WORK)
    assert [p.work_h for p in plan.phases] == [1.5, 0.75, 3, 0.75]
    assert [p.elapsed_h for p in plan.phases] == [2, 1, 4, 1]
    assert [p.standby_h for p in plan.phases] == [0.5, 0.25, 1, 0.25]
    assert (plan.work_h, plan.standby_h, plan.elapsed_h) == (6, 2, 8)


def test_all_weather_usable_at_crane_rating():
    plan = estimate_sequence(WORK, weather_pct=100, dynamic_load_te=64, capacity_te=64)
    assert plan.available_pct == 100
    assert (plan.work_h, plan.standby_h, plan.elapsed_h) == (6, 0, 6)


@pytest.mark.parametrize("weather, capacity", [(75, 60), (0, 100)])
def test_veto_or_no_workable_weather_has_no_finish(weather, capacity):
    # A 64 t load exceeds 60 t even in favourable seas. A zero fraction
    # likewise yields no finite allowance, even with 36 t to spare.
    plan = estimate_sequence(
        WORK, weather_pct=weather, dynamic_load_te=64, capacity_te=capacity
    )
    assert plan.weather_pct == weather
    assert plan.available_pct == 0
    assert plan.work_h == 6
    assert plan.standby_h is plan.elapsed_h is None
    assert all(p.elapsed_h is p.standby_h is None for p in plan.phases)


@pytest.mark.parametrize(
    "work",
    [
        {},
        {"": 1},
        {"Lift": 0},
        {"Lift": -1},
        {"Lift": np.inf},
        {"Lift": np.nan},
        {"Lift": True},
    ],
)
def test_invalid_phase(work):
    with pytest.raises(ValueError):
        estimate_sequence(work, weather_pct=75, dynamic_load_te=64, capacity_te=100)


@pytest.mark.parametrize(
    "weather, load, capacity",
    [
        (-1, 64, 100),
        (101, 64, 100),
        (np.nan, 64, 100),
        (75, 0, 100),
        (75, np.inf, 100),
        (75, 64, -1),
        (75, 64, np.nan),
    ],
)
def test_invalid_weather_or_crane_input(weather, load, capacity):
    with pytest.raises(ValueError):
        estimate_sequence(
            WORK, weather_pct=weather, dynamic_load_te=load, capacity_te=capacity
        )


def test_chart_uses_the_wave_fixture_and_both_crane_ratings(wave_limit_case):
    from examples.demos.gtm.media import installation_sequence as demo

    envelope, hs, tp, counts = wave_limit_case
    np.testing.assert_array_equal(demo.HS_M, hs)
    np.testing.assert_array_equal(demo.TP_S, tp)
    np.testing.assert_array_equal(demo.COUNTS, counts)
    np.testing.assert_array_equal(demo.ENVELOPE.tp_limits_s, envelope.tp_limits_s)
    assert demo.WORK_H == WORK

    # Linear rating between 100 and 60 t drops 4 t/m. The 40 × 1.6 = 64 t
    # demand just fits at 19 m. At 20 m even the three fair observations fail.
    near = demo.plan_at(10)
    assert (near.dynamic_load_te, near.capacity_te, near.elapsed_h) == (64, 100, 8)
    assert demo.plan_at(19).available_pct == 75
    far = demo.plan_at(20)
    assert (far.weather_pct, far.capacity_te, far.available_pct) == (75, 60, 0)
    assert far.elapsed_h is None
    with pytest.raises(ValueError):
        demo.plan_at(21)


def test_chart_shows_work_standby_and_weighted_counts():
    from examples.demos.gtm.media import installation_sequence as demo

    fig = demo.chart()
    fig.canvas.draw()
    labels = [t.get_text() for t in fig.texts]
    assert any("6 h" in s and "8 h" in s and "75%" in s for s in labels)
    assert any("3 of 4" in s for s in labels)
    bars = fig.axes[0].containers
    assert [b.get_width() for b in bars[0]] == [1.5, 0.75, 3, 0.75]
    assert [b.get_width() for b in bars[1]] == [0.5, 0.25, 1, 0.25]


def test_preview_phase_boundaries():
    from examples.demos.gtm.media import installation_sequence as demo

    plan = demo.plan_at(10)
    scene = demo.chart().axes[1]
    # Frames show the end of each tenth of an hour. The four phases use
    # 20, 10, 40 and 10 frames and finish at hours 2, 3, 7 and 8.
    for name, first, last in [
        ("Approach", 0.1, 2.0),
        ("Crane deployment", 2.1, 3.0),
        ("Lowering", 3.1, 7.0),
        ("Touchdown", 7.1, 8.0),
    ]:
        for hour in (first, last):
            demo._scene(scene, plan, hour)
            assert scene.texts[0].get_text() == name
