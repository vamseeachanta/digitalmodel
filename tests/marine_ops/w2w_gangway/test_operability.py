import numpy as np
import pytest

from digitalmodel.citations import CitationResolutionError, validate_citation
from digitalmodel.marine_ops.w2w_gangway import (
    GangwayEnvelope,
    LandingPoint,
    compute_relative_rao,
    gangway_operability_table,
)


def test_sov_spar_crossings_and_weighted_table(sov_spar):
    table = gangway_operability_table(*sov_spar)
    short, long = table.limits
    # Effective vertical RAO = 1.1 - 20 * 0.01 - 0.4 = 0.5 m/m.
    # Significant amplitude = 2 * 0.5 * Hs/4. Travel governs at 12 s.
    assert long.criterion == "heave"
    assert long.hs_limit_m == pytest.approx(0.55 / 0.25)
    assert short.criterion == "velocity"
    # JONSWAP gamma 3.3 at Tp = 6 s: velocity amplitude 2 * 0.5 * sqrt(m2) is
    # 0.3342 m/s per metre of Hs, so 0.46 m/s is reached at 1.3765 m.
    assert short.hs_limit_m == pytest.approx(1.3765, rel=1e-3)
    assert table.operable.tolist() == [[True, True], [False, True], [False, False]]
    assert table.operability_pct == pytest.approx(55)
    assert table.persistence is None


def test_persistence_uses_observed_periods_including_off_grid(sov_spar):
    table = gangway_operability_table(
        *sov_spar,
        hs_timeseries=[2, 2, 2, 2, 2],
        tp_timeseries=[12, 11, 6, 6, 12],
        time_step_hours=1.5,
    )
    stats = table.persistence
    assert stats.num_windows == 2
    assert stats.max_window_hours == 3
    assert stats.total_hours_below == 4.5


@pytest.mark.parametrize(
    "dof, criterion, limit",
    [
        ("surge", "telescope", 2),
        ("sway", "slew", 20 * np.tan(np.deg2rad(5))),
        ("heave", "inclination", 20 * np.tan(np.deg2rad(10))),
    ],
)
def test_travel_limits_at_worst_heading(sov_spar, make_rao, dof, criterion, limit):
    scatter, gangway, _ = sov_spar
    gangway = gangway.model_copy(
        update=dict(heave_comp_m=10, max_velocity_mps=100, max_acceleration_mps2=100)
    )
    point = LandingPoint(sov_xyz_m=(20, 0, 0), floater_xyz_m=(0, 0, 0))
    relative = compute_relative_rao(make_rao(**{dof: [1, 2]}), make_rao(), point)
    result = gangway_operability_table(scatter, gangway, relative)
    for band in result.limits:
        assert band.heading_deg == 90
        assert band.criterion == criterion
        assert band.hs_limit_m == pytest.approx(limit)


def test_acceleration_scales_as_inverse_period_squared(sov_spar):
    scatter, gangway, relative = sov_spar
    gangway = gangway.model_copy(update=dict(max_acceleration_mps2=0.01))
    # Compare at equal dimensionless bandwidth. A constant RAO has no
    # convergent fourth moment as the integration band grows.
    relative.omega_rad_s[-1] = 20.
    short = gangway_operability_table(scatter, gangway, relative).limits[0]
    relative.omega_rad_s[-1] /= 2
    long = gangway_operability_table(scatter, gangway, relative).limits[1]
    assert short.criterion == long.criterion == "acceleration"
    assert long.hs_limit_m == pytest.approx(4 * short.hs_limit_m)


def test_zero_relative_response_has_no_crossing(sov_spar):
    scatter, gangway, relative = sov_spar
    relative.xyz.fill(0)
    relative.sov_pitch_rad_per_m.fill(0)
    table = gangway_operability_table(scatter, gangway, relative)
    assert table.operability_pct == 100
    assert all(band.criterion is None for band in table.limits)


def test_insufficient_spectral_coverage(sov_spar):
    sov_spar[2].omega_rad_s[-1] = 1.5
    with pytest.raises(ValueError, match="coverage"):
        gangway_operability_table(*sov_spar)


def test_peak_enhancement_is_an_input(sov_spar):
    default = gangway_operability_table(*sov_spar).limits[0]
    broad = gangway_operability_table(*sov_spar, gamma=1.0).limits[0]
    # A broader spectrum has more energy above the peak, so velocity governs sooner.
    assert broad.criterion == default.criterion == "velocity"
    assert broad.hs_limit_m < default.hs_limit_m


def test_scatter_is_weighted_by_counts(sov_spar):
    scatter, gangway, relative = sov_spar
    counts = scatter.model_copy(update={"occurrences": [[2, 3], [4, 1], [0, 0]]})
    # Operable cells: both at Hs 1 m and the long period at Hs 2 m.
    assert gangway_operability_table(counts, gangway, relative).operability_pct == pytest.approx(60)


@pytest.mark.parametrize("bad", [[[1]], [[0, 0]] * 3, [[1, -1]] * 3, [[1, np.nan]] * 3])
def test_invalid_occurrences(sov_spar, bad):
    scatter, gangway, relative = sov_spar
    with pytest.raises(ValueError, match="occurrences"):
        gangway_operability_table(scatter.model_copy(update={"occurrences": bad}), gangway, relative)


@pytest.mark.parametrize("field, value", [("slew_deg", 91), ("inclination_deg", 90), ("inclination_deg", None)])
def test_angle_limits_are_required_and_bounded(sov_spar, field, value):
    values = sov_spar[1].model_dump()
    values[field] = value
    if value is None:
        del values[field]
    with pytest.raises(ValueError, match=field):
        GangwayEnvelope(**values)


def test_invalid_envelope(sov_spar):
    values = sov_spar[1].model_dump()
    values["nominal_length_m"] = values["telescope_max_m"]
    with pytest.raises(ValueError, match="nominal length"):
        GangwayEnvelope(**values)


def test_citation_resolves_and_fails_closed(sov_spar, monkeypatch, tmp_path):
    table = gangway_operability_table(*sov_spar)
    assert table.citation.code_id == "dnv-st-0358"
    validate_citation(table.citation)
    (tmp_path / "wikis").mkdir()
    monkeypatch.setenv("LLM_WIKI_PATH", str(tmp_path))
    with pytest.raises(CitationResolutionError, match="dnv-st-0358"):
        gangway_operability_table(*sov_spar)


def test_reaching_telescope_limit_stops_transfer(sov_spar):
    scatter, gangway, relative = sov_spar
    relative.xyz[:] = [2, 0, 0]  # Significant axial travel equals Hs.
    gangway = gangway.model_copy(
        update=dict(max_velocity_mps=100, max_acceleration_mps2=100)
    )
    table = gangway_operability_table(
        scatter, gangway, relative, hs_timeseries=[1.99, 2], tp_timeseries=[12, 12]
    )
    assert table.operable.tolist() == [[True, True], [False, False], [False, False]]
    assert table.persistence.total_hours_below == 3


@pytest.mark.parametrize(
    "kwargs",
    [
        {"hs_timeseries": [1]},
        {"hs_timeseries": [1, 2], "tp_timeseries": [6]},
        {"hs_timeseries": [1], "tp_timeseries": [np.nan]},
        {"hs_timeseries": [1], "tp_timeseries": [6], "time_step_hours": 0},
    ],
)
def test_invalid_observations(sov_spar, kwargs):
    with pytest.raises(ValueError):
        gangway_operability_table(*sov_spar, **kwargs)


def test_ramp_inclination_uses_pedestal_instead_of_uncompensated_tip(sov_spar):
    scatter, gangway, relative = sov_spar
    # With a 1 degree operating angle, pedestal-to-target motion of
    # 1.1 - 0.4 = 0.7 m/m governs over tip motion of 0.5 m/m.
    gangway = gangway.model_copy(update={"inclination_deg": 1})
    table = gangway_operability_table(scatter, gangway, relative)
    for band in table.limits:
        assert band.criterion == "inclination"
        assert band.hs_limit_m == pytest.approx(20 * np.tan(np.deg2rad(1)) / 0.35)


# Code-review fixes for the module report (#7999).
REVIEW_ENVELOPE = dict(
    nominal_length_m=20, telescope_min_m=17, telescope_max_m=22, slew_deg=5,
    inclination_deg=10, heave_comp_m=0.55, max_velocity_mps=0.46,
    max_acceleration_mps2=3,
)


@pytest.mark.parametrize("field", sorted(REVIEW_ENVELOPE))
def test_envelope_refuses_boolean_limits(field):
    # True was taken as 1 (1 deg slew, 1 m heave allowance) without notice.
    with pytest.raises(ValueError):
        GangwayEnvelope(**{**REVIEW_ENVELOPE, field: True})


@pytest.mark.parametrize("side", ["sov_xyz_m", "floater_xyz_m"])
def test_landing_point_refuses_boolean_lever_arms(side):
    arms = {"sov_xyz_m": (20, 0, 0), "floater_xyz_m": (0, 0, 0)}
    arms[side] = (True, 0, 0)
    with pytest.raises(ValueError):
        LandingPoint(**arms)


@pytest.mark.parametrize(
    "keywords",
    [
        {"gamma": True},  # was a Pierson-Moskowitz shape (gamma 1)
        {"time_step_hours": True, "hs_timeseries": [1.0], "tp_timeseries": [12.0]},
    ],
)
def test_operability_refuses_boolean_keywords(sov_spar, keywords):
    with pytest.raises(ValueError, match="boolean"):
        gangway_operability_table(*sov_spar, **keywords)


@pytest.mark.parametrize("flag", [np.bool_(True), np.array(True)])
def test_numpy_flags_cannot_increase_operating_window(sov_spar, flag):
    records = dict(hs_timeseries=[2.5], tp_timeseries=[12.0])
    result = gangway_operability_table(*sov_spar, **records)
    assert result.persistence.total_hours_below == 0
    with pytest.raises(ValueError, match="boolean"):
        GangwayEnvelope(**{**REVIEW_ENVELOPE, "heave_comp_m": flag})
    with pytest.raises(ValueError, match="boolean"):
        LandingPoint(sov_xyz_m=(20, 0, flag), floater_xyz_m=(0, 0, 0))
    for key in ("gamma", "time_step_hours"):
        with pytest.raises(ValueError, match="boolean"):
            gangway_operability_table(*sov_spar, **records, **{key: flag})
