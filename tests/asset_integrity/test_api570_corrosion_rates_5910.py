"""API 570 short-term and long-term corrosion rates (#5910, slice 1).

Synthetic readings only. Rates follow API 570 clause 7.1.1:
    long-term  = (t_initial  - t_actual) / years between them
    short-term = (t_previous - t_actual) / years between them
The screen takes the larger rate so a recent spike is never averaged away,
and a slowing rate never hides the longer history.
"""

from __future__ import annotations

import pytest

from digitalmodel.asset_integrity import inspection_planning as ip


def test_short_term_spike_governs():
    # t_initial 6.00 (yr 0), t_previous 5.90 (yr 8), t_actual 5.50 (yr 10)
    # LT = 0.50 / 10 = 0.05 mm/yr; ST = 0.40 / 2 = 0.20 mm/yr
    rates = ip.api570_corrosion_rates(
        initial_mm=6.00, previous_mm=5.90, current_mm=5.50,
        years_since_initial=10.0, years_since_previous=2.0,
    )
    assert rates.long_term_mm_yr == pytest.approx(0.05)
    assert rates.short_term_mm_yr == pytest.approx(0.20)
    assert rates.governing_mm_yr == pytest.approx(0.20)
    assert rates.governing_basis == "short-term"


def test_long_term_governs_when_rate_slows():
    # t_initial 6.00 (yr 0), t_previous 5.40 (yr 10), t_actual 5.30 (yr 12)
    # LT = 0.70 / 12 = 0.058333; ST = 0.10 / 2 = 0.05
    rates = ip.api570_corrosion_rates(6.00, 5.40, 5.30, 12.0, 2.0)
    assert rates.long_term_mm_yr == pytest.approx(0.7 / 12.0)
    assert rates.short_term_mm_yr == pytest.approx(0.05)
    assert rates.governing_basis == "long-term"
    assert rates.governing_mm_yr == pytest.approx(0.7 / 12.0)


def test_plan_uses_governing_rate_and_says_so():
    # Spike case, t_req 4.00: RL = 1.50 / 0.20 = 7.5 yr; half-life 3.75 yr
    plan = ip.plan_inspection(
        current_mm=5.50, required_mm=4.00, code_max_interval_years=10.0,
        previous_mm=5.90, years_between=2.0,
        initial_mm=6.00, years_since_initial=10.0,
    )
    assert plan.corrosion_rate_mm_yr == pytest.approx(0.20)
    assert plan.remaining_life_years == pytest.approx(7.5)
    assert plan.next_inspection_interval_years == pytest.approx(3.75)
    assert any("short-term" in n for n in plan.notes)


def test_router_does_not_drop_initial_reading(tmp_path):
    # Slowing case through the YAML router, t_req 4.00, code max 20 yr:
    # governing LT 0.058333 -> RL = 1.30 / 0.058333 = 22.286 yr, half 11.143.
    # Short-term alone (0.05) would give RL 26.0 yr: unconservative.
    cfg = {
        "_config_dir_path": str(tmp_path),
        "inspection_planning": {
            "thickness": {"current_mm": 5.30, "required_mm": 4.00},
            "corrosion": {
                "previous_mm": 5.40, "years_between": 2.0,
                "initial_mm": 6.00, "years_since_initial": 12.0,
            },
            "design": {"code_max_interval_years": 20.0},
        },
    }
    result = ip.router(cfg)["inspection_planning"]["result"]
    assert result["remaining_life_years"] == pytest.approx(1.30 * 12.0 / 0.70)
    assert result["next_inspection_interval_years"] == pytest.approx(
        1.30 * 12.0 / 0.70 / 2.0
    )


def test_no_measured_loss_gives_zero_rate_with_note():
    rates = ip.api570_corrosion_rates(6.00, 5.95, 5.98, 10.0, 2.0)
    assert rates.short_term_mm_yr < 0.0
    assert rates.governing_mm_yr == pytest.approx(0.002)
    rates = ip.api570_corrosion_rates(5.90, 5.95, 5.98, 10.0, 2.0)
    assert rates.governing_mm_yr == 0.0
    assert any("no measurable metal loss" in n for n in rates.notes)


@pytest.mark.parametrize(
    "args",
    [
        (6.0, 5.9, 5.5, 2.0, 10.0),   # previous reading older than initial
        (6.0, 5.9, 5.5, 10.0, 0.0),   # zero interval
        (6.0, 5.9, float("nan"), 10.0, 2.0),
        (6.0, -1.0, 5.5, 10.0, 2.0),
    ],
)
def test_rejects_bad_inputs(args):
    with pytest.raises(ValueError):
        ip.api570_corrosion_rates(*args)


def test_initial_reading_needs_previous_reading():
    with pytest.raises(ValueError):
        ip.plan_inspection(
            current_mm=5.5, required_mm=4.0, code_max_interval_years=10.0,
            initial_mm=6.0, years_since_initial=10.0,
        )
