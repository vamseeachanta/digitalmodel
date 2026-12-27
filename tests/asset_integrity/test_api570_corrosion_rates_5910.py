"""API 570 short-term and long-term corrosion rates (#5910, slice 1).

Synthetic readings only. Rates follow API 570 §7.1.2 (API's public Piping
Inspector Body of Knowledge, 5th edition, February 2024):
    long-term  = (t_initial  - t_actual) / years between them
    short-term = (t_previous - t_actual) / years between them
The screen chooses the larger rate (its own choice, not a quoted code rule), so
a recent spike is never averaged away and a slowing rate never hides the longer
history. Wall gain with no measured loss grants no pass.
"""

from __future__ import annotations

import warnings

import numpy as np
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
    # Review round 2, point 2: §7.1.2, and the max named as the screen's choice
    assert "§7.1.2" in plan.notes[0]
    assert "7.1.1" not in plan.notes[0]
    assert "screen's choice" in plan.notes[0]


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
    # Both rates zero: a measured zero.
    rates = ip.api570_corrosion_rates(6.00, 6.00, 6.00, 10.0, 2.0)
    assert rates.governing_mm_yr == 0.0
    assert rates.governing_basis == "none"
    assert any("no measurable metal loss" in n for n in rates.notes)


@pytest.mark.parametrize(
    "readings",
    [
        # LT = (5.90-5.98)/10 = -0.008; ST = (5.95-5.98)/2 = -0.015
        (5.90, 5.95, 5.98),
        # LT = (6.00-6.00)/10 = 0; ST = (5.95-6.00)/2 = -0.025
        (6.00, 5.95, 6.00),
    ],
)
def test_wall_gain_without_loss_is_unresolved_not_zero(readings):
    rates = ip.api570_corrosion_rates(*readings, 10.0, 2.0)
    assert rates.governing_basis == "unresolved"
    assert rates.governing_mm_yr == 0.0  # floor only
    assert any("verify the readings" in n for n in rates.notes)


# Review round 2, point 1: LT = (6.00-6.01)/10 = -0.001 mm/yr and
# ST = (5.90-6.01)/2 = -0.055 mm/yr. Before the fix this passed with life None
# and a 10 yr interval. A 100 yr life on 6.01-5.89 = 0.12 mm needs a rate of
# at most 0.12/100 = 0.0012 mm/yr, which these readings do not establish.
_GAIN_CASE = dict(
    current_mm=6.01, required_mm=5.89, code_max_interval_years=10,
    previous_mm=5.90, years_between=2, initial_mm=6.00,
    years_since_initial=10, required_remaining_life_years=100,
)


def test_planner_grants_no_pass_on_unresolved_gain():
    with pytest.raises(ValueError, match="wall gain"):
        ip.plan_inspection(**_GAIN_CASE)


def test_router_grants_no_pass_on_unresolved_gain(tmp_path):
    case = _GAIN_CASE
    cfg = {
        "_config_dir_path": str(tmp_path),
        "inspection_planning": {
            "thickness": {"current_mm": case["current_mm"],
                          "required_mm": case["required_mm"]},
            "corrosion": {
                "previous_mm": case["previous_mm"],
                "years_between": case["years_between"],
                "initial_mm": case["initial_mm"],
                "years_since_initial": case["years_since_initial"],
            },
            "design": {
                "code_max_interval_years": case["code_max_interval_years"],
                "required_remaining_life_years":
                    case["required_remaining_life_years"],
            },
        },
    }
    with pytest.raises(ValueError, match="wall gain"):
        ip.router(cfg)


def test_unresolved_gain_at_or_below_tmin_still_fails_now():
    # allowance 5.95-6.00 = -0.05 mm; LT (5.92-5.95)/10 = -0.003,
    # ST (5.90-5.95)/2 = -0.025: fail now, and no rate is claimed.
    plan = ip.plan_inspection(
        current_mm=5.95, required_mm=6.00, code_max_interval_years=10.0,
        previous_mm=5.90, years_between=2.0,
        initial_mm=5.92, years_since_initial=10.0,
    )
    assert plan.screening_status == "fail"
    assert plan.next_inspection_interval_years == 0.0
    assert plan.corrosion_rate_mm_yr is None
    assert any("verify the readings" in n for n in plan.notes)


def test_int32_readings():
    i32 = np.int32
    # LT = (10-8)/10 = 0.2; ST = (9-8)/2 = 0.5 governs; RL = (8-4)/0.5 = 8.0;
    # half-life 4.0 < code max 20 -> interval 4.0
    plan = ip.plan_inspection(
        current_mm=i32(8), required_mm=i32(4), code_max_interval_years=i32(20),
        previous_mm=i32(9), years_between=i32(2),
        initial_mm=i32(10), years_since_initial=i32(10),
    )
    assert plan.corrosion_rate_mm_yr == pytest.approx(0.5)
    assert plan.remaining_life_years == pytest.approx(8.0)
    assert plan.next_inspection_interval_years == pytest.approx(4.0)
    assert plan.screening_status == "pass"
    # int32 gain: LT (8-9)/10 = -0.1, ST (8-9)/2 = -0.5 -> no pass
    with pytest.raises(ValueError, match="wall gain"):
        ip.plan_inspection(
            current_mm=i32(9), required_mm=i32(4), code_max_interval_years=i32(20),
            previous_mm=i32(8), years_between=i32(2),
            initial_mm=i32(8), years_since_initial=i32(10),
        )


@pytest.mark.parametrize("field", ["initial_mm", "years_since_initial"])
def test_planner_rejects_nan_baseline(field):
    kwargs = dict(
        current_mm=5.50, required_mm=4.00, code_max_interval_years=10.0,
        previous_mm=5.90, years_between=2.0,
        initial_mm=6.00, years_since_initial=10.0,
    )
    kwargs[field] = float("nan")
    with pytest.raises(ValueError):
        ip.plan_inspection(**kwargs)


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


# Review round 3, point 1: unsigned readings must not wrap on subtraction.
# Readings 8 -> 8 -> 9 mm: LT = (8-9)/10 = -0.1, ST = (8-9)/2 = -0.5 mm/yr.
# In uint16, 8-9 wraps to 65535, which gave ST = 32767.5 mm/yr and a pass.
_UINT_GAIN = dict(
    current_mm=9, code_max_interval_years=10,
    previous_mm=8, years_between=2, initial_mm=8, years_since_initial=10,
)


@pytest.mark.parametrize("dtype", [np.uint8, np.uint16, np.uint32, np.uint64])
def test_unsigned_gain_below_tmin_fails_now(dtype):
    # t_min 10 mm: allowance 9-10 = -1 mm (uint16 wrapped it to 65535).
    case = {k: dtype(v) for k, v in _UINT_GAIN.items()}
    with warnings.catch_warnings():
        warnings.simplefilter("error")  # no overflow warning either
        plan = ip.plan_inspection(required_mm=dtype(10), **case)
    assert plan.screening_status == "fail"
    assert plan.corrosion_allowance_remaining_mm == -1.0
    assert plan.remaining_life_years == 0.0
    assert plan.next_inspection_interval_years == 0.0
    assert plan.corrosion_rate_mm_yr is None


@pytest.mark.parametrize("dtype", [np.uint8, np.uint16, np.uint32, np.uint64])
def test_unsigned_gain_above_tmin_grants_no_pass(dtype):
    # t_min 4 mm: allowance 9-4 = 5 mm is valid; both rates show gain.
    case = {k: dtype(v) for k, v in _UINT_GAIN.items()}
    with warnings.catch_warnings():
        warnings.simplefilter("error")
        with pytest.raises(ValueError, match="wall gain"):
            ip.plan_inspection(required_mm=dtype(4), **case)


def test_unsigned_rates_are_signed_floats():
    u = np.uint16
    rates = ip.api570_corrosion_rates(u(8), u(8), u(9), u(10), u(2))
    assert rates.long_term_mm_yr == pytest.approx(-0.1)
    assert rates.short_term_mm_yr == pytest.approx(-0.5)
    assert rates.governing_basis == "unresolved"
    assert type(rates.long_term_mm_yr) is float
    assert type(rates.short_term_mm_yr) is float


def test_unsigned_two_point_gain_is_rejected():
    # Two-point path: (8-9)/2 = -0.5 mm/yr, a gain. uint16 gave +32767.5.
    u = np.uint16
    assert ip.corrosion_rate_mm_yr(u(8), u(9), u(2)) == pytest.approx(-0.5)
    with pytest.raises(ValueError, match="non-negative"):
        ip.plan_inspection(
            current_mm=u(9), required_mm=u(4), code_max_interval_years=10,
            previous_mm=u(8), years_between=u(2),
        )


def test_unsigned_allowance_with_given_rate_fails_now():
    # Rate given directly, 0.1 mm/yr; allowance 9-10 = -1 mm, not 65535.
    u = np.uint16
    plan = ip.plan_inspection(
        current_mm=u(9), required_mm=u(10), code_max_interval_years=10,
        corrosion_rate=0.1,
    )
    assert plan.screening_status == "fail"
    assert plan.corrosion_allowance_remaining_mm == -1.0


def test_unsigned_loss_matches_int32():
    # Same as the int32 case: LT 0.2, ST 0.5 governs, RL (8-4)/0.5 = 8 yr,
    # interval 4 yr. Results are plain floats.
    u = np.uint8
    plan = ip.plan_inspection(
        current_mm=u(8), required_mm=u(4), code_max_interval_years=u(20),
        previous_mm=u(9), years_between=u(2),
        initial_mm=u(10), years_since_initial=u(10),
    )
    assert plan.corrosion_rate_mm_yr == pytest.approx(0.5)
    assert plan.remaining_life_years == pytest.approx(8.0)
    assert plan.next_inspection_interval_years == pytest.approx(4.0)
    assert type(plan.corrosion_allowance_remaining_mm) is float


def test_router_without_corrosion_section_needs_a_rate(tmp_path):
    cfg = {
        "_config_dir_path": str(tmp_path),
        "inspection_planning": {
            "thickness": {"current_mm": 5.5, "required_mm": 4.0},
        },
    }
    with pytest.raises(ValueError, match="supply corrosion_rate"):
        ip.router(cfg)


# Review round 4, point 1: the router turned a YAML boolean into 1.0 or 0.0.
# Slowing case with a 24 yr requirement. initial_mm true became 1 mm:
# LT = (1-5.30)/12 = -0.358333, ST = (5.40-5.30)/2 = 0.05 governed,
# life 1.30/0.05 = 26 yr >= 24 and interval 13 yr: a pass with no baseline.
def _slowing_cfg(tmp_path, initial_mm=6.0):
    return {
        "_config_dir_path": str(tmp_path),
        "inspection_planning": {
            "thickness": {"current_mm": 5.30, "required_mm": 4},
            "corrosion": {"previous_mm": 5.40, "years_between": 2,
                          "initial_mm": initial_mm, "years_since_initial": 12},
            "design": {"code_max_interval_years": 20,
                       "required_remaining_life_years": 24},
        },
    }


def test_router_numeric_baseline_control(tmp_path):
    # LT = 0.70/12 = 0.058333 governs: life 1.30*12/0.70 = 22.285714 < 24.
    result = ip.router(_slowing_cfg(tmp_path))["inspection_planning"]["result"]
    assert result["remaining_life_years"] == pytest.approx(1.30 * 12 / 0.70)
    assert result["next_inspection_interval_years"] == pytest.approx(1.30 * 6 / 0.70)
    assert result["screening_status"] == "fail"


_ROUTER_FIELDS = [
    ("thickness", "current_mm"), ("thickness", "required_mm"),
    ("corrosion", "previous_mm"), ("corrosion", "years_between"),
    ("corrosion", "initial_mm"), ("corrosion", "years_since_initial"),
    ("design", "code_max_interval_years"),
    ("design", "required_remaining_life_years"),
]


@pytest.mark.parametrize("flag", [True, False, np.bool_(True)])
@pytest.mark.parametrize("section,field", _ROUTER_FIELDS)
def test_router_rejects_boolean_input(tmp_path, section, field, flag):
    cfg = _slowing_cfg(tmp_path)
    cfg["inspection_planning"][section][field] = flag
    with pytest.raises(TypeError, match=field):
        ip.router(cfg)
    assert not any(tmp_path.rglob("*.json"))  # no summary published


@pytest.mark.parametrize("flag", [True, False])
def test_router_rejects_boolean_rate(tmp_path, flag):
    cfg = {
        "_config_dir_path": str(tmp_path),
        "inspection_planning": {
            "thickness": {"current_mm": 5.30, "required_mm": 4},
            "corrosion": {"rate_mm_per_year": flag},
        },
    }
    with pytest.raises(TypeError, match="corrosion_rate"):
        ip.router(cfg)
    assert not any(tmp_path.rglob("*.json"))


def test_router_rejects_nan_baseline(tmp_path):
    with pytest.raises(ValueError):
        ip.router(_slowing_cfg(tmp_path, initial_mm=float("nan")))
    assert not any(tmp_path.rglob("*.json"))


def test_nan_current_reading_is_rejected():
    with pytest.raises(ValueError):
        ip.plan_inspection(
            current_mm=np.float32("nan"), required_mm=4.0,
            code_max_interval_years=10.0, corrosion_rate=0.1,
        )


def test_required_life_cannot_be_negative():
    with pytest.raises(ValueError, match="required_remaining_life_years"):
        ip.plan_inspection(10, 8, 10, 0.5, required_remaining_life_years=-1)


def test_explicit_rate_cannot_mask_readings():
    # (12 - 10)/1 = 2 mm/yr, so 2 mm lasts 1 yr, below the 5 yr requirement.
    case = dict(previous_mm=12, years_between=1, required_remaining_life_years=5)
    measured = ip.plan_inspection(10, 8, 10, **case)
    assert measured.remaining_life_years == 1
    assert measured.screening_status == "fail"
    with pytest.raises(ValueError, match="corrosion_rate"):
        ip.plan_inspection(10, 8, 10, corrosion_rate=0, **case)


@pytest.mark.parametrize("section", ["thickness", "corrosion", "design"])
def test_empty_inspection_section(section):
    settings = {"thickness": {"current_mm": 10, "required_mm": 8}, section: None}
    with pytest.raises(ValueError, match=section):
        ip.router({"inspection_planning": settings})
