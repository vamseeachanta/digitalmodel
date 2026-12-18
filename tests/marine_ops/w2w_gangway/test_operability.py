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
    assert long.hs_limit_significant_m == pytest.approx(0.55 / 0.25)
    assert short.criterion == "velocity"
    assert short.hs_limit_significant_m == pytest.approx(1.3765, rel=1e-3)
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
        ("sway", "slew", 20 * np.sin(np.deg2rad(5))),
        ("heave", "inclination", 20 * np.deg2rad(10)),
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
        assert band.hs_limit_significant_m == pytest.approx(limit)


def test_acceleration_scales_as_inverse_period_squared(sov_spar):
    scatter, gangway, relative = sov_spar
    gangway = gangway.model_copy(update=dict(max_acceleration_mps2=0.01))
    short, long = gangway_operability_table(scatter, gangway, relative).limits
    assert short.criterion == long.criterion == "acceleration"
    assert long.hs_limit_significant_m == pytest.approx(4 * short.hs_limit_significant_m)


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
        assert band.hs_limit_significant_m == pytest.approx(20 * np.deg2rad(1) / 0.35)


def test_inclination_requires_equipment_input(sov_spar):
    values = sov_spar[1].model_dump()
    values.pop("inclination_deg", None)
    with pytest.raises(ValueError, match="inclination_deg"):
        GangwayEnvelope(**values)
    values["inclination_deg"] = 15
    assert GangwayEnvelope(**values).inclination_deg == 15


@pytest.mark.parametrize("angle", [30, 90])
def test_slew_uses_lateral_tip_offset(sov_spar, make_rao, angle):
    scatter, gangway, _ = sov_spar
    gangway = gangway.model_copy(update=dict(
        slew_deg=angle, heave_comp_m=100,
        max_velocity_mps=100, max_acceleration_mps2=100,
    ))
    point = LandingPoint(sov_xyz_m=(20, 0, 0), floater_xyz_m=(0, 0, 0))
    relative = compute_relative_rao(make_rao(sway=1), make_rao(), point)
    table = gangway_operability_table(scatter, gangway, relative)
    for band in table.limits:
        assert band.criterion == "slew"
        assert band.hs_limit_significant_m == pytest.approx(
            2 * 20 * np.sin(np.deg2rad(angle))
        )


def test_slew_above_ninety_degrees_rejected(sov_spar):
    values = sov_spar[1].model_dump()
    values["slew_deg"] = 91
    with pytest.raises(ValueError, match="slew_deg"):
        GangwayEnvelope(**values)
