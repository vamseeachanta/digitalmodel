"""Real-file GridRAO.from_file validation (digitalmodel #1358).

Exercises the AQWA/OrcaFlex file path (unified_rao_reader -> UnifiedRAOData ->
GridRAO), which the rest of the suite covers only with analytic RAOs. Uses a
tiny hand-authored OrcaFlex-schema fixture with known values.
"""

from pathlib import Path

import numpy as np
import pytest

from digitalmodel.motion_forecast import (
    AnalyticRAO,
    GridRAO,
    WaveComponent,
    WaveForecast,
    reconstruct_motion,
)
from digitalmodel.motion_forecast.conventions import RAOSource

FIXTURE = str(Path(__file__).parent / "fixtures" / "orcaflex_rao_min.yml")
W10 = 2.0 * np.pi / 10.0  # rad/s for the 10 s period node


def test_from_file_parses_known_node_values():
    g = GridRAO.from_file(FIXTURE, RAOSource.ORCAFLEX)
    assert np.allclose(np.sort(g.freqs), [2 * np.pi / 10.0, 2 * np.pi / 5.0])
    assert np.allclose(np.sort(g.headings), [0.0, 90.0])
    H = g.H("heave", W10, 0.0)               # node: amp 0.80, phase 30 deg
    assert abs(H) == pytest.approx(0.80, abs=1e-9)
    assert np.degrees(np.angle(H)) == pytest.approx(30.0, abs=1e-9)
    assert abs(g.H("pitch", W10, 0.0)) == pytest.approx(1.5, abs=1e-9)  # deg/m


def test_aqwa_source_normalises_phase_sign():
    orca = GridRAO.from_file(FIXTURE, RAOSource.ORCAFLEX).H("heave", W10, 0.0)
    aqwa = GridRAO.from_file(FIXTURE, RAOSource.AQWA).H("heave", W10, 0.0)
    assert np.degrees(np.angle(orca)) == pytest.approx(30.0, abs=1e-9)
    assert np.degrees(np.angle(aqwa)) == pytest.approx(-30.0, abs=1e-9)  # AQWA -> canonical


def test_complex_interpolation_between_heading_nodes():
    g = GridRAO.from_file(FIXTURE, RAOSource.ORCAFLEX)
    # heave amp is 0.80 at heading 0 and 0.85 at heading 90 -> 45 deg lands between
    mid = abs(g.H("heave", W10, 45.0))
    assert 0.80 < mid < 0.85


def test_file_rao_flows_through_reconstruct():
    g = GridRAO.from_file(FIXTURE, RAOSource.ORCAFLEX)
    fc = WaveForecast([WaveComponent(W10, 1.0, 0.0, heading=0.0)], horizon=40.0)
    mf = reconstruct_motion(fc, g, dt=0.05)
    # single component through a 0.80 m/m heave RAO -> heave amplitude ~ 0.80
    # (sampled peak of a cosine slightly underestimates the true amplitude)
    assert mf.max_abs("heave") == pytest.approx(0.80, rel=5e-3)


# #7107: GridRAO.H held the edge value outside the grid. A forecast component
# at a period or heading the RAO does not cover took the nearest node's transfer
# silently; a heading of 180 deg on a 0-90 deg grid read the 90 deg beam-sea RAO.
W20 = 2.0 * np.pi / 20.0  # rad/s, below the lowest grid frequency (10 s period)
W3 = 2.0 * np.pi / 3.0    # rad/s, above the highest grid frequency (5 s period)


@pytest.mark.parametrize("omega", [W20, W3, float("nan")])
def test_frequency_outside_grid_is_refused(omega):
    g = GridRAO.from_file(FIXTURE, RAOSource.ORCAFLEX)
    with pytest.raises(ValueError, match="frequency"):
        g.H("heave", omega, 0.0)


@pytest.mark.parametrize("heading", [180.0, -45.0, 135.0, float("nan")])
def test_heading_outside_grid_is_refused(heading):
    g = GridRAO.from_file(FIXTURE, RAOSource.ORCAFLEX)
    with pytest.raises(ValueError, match="heading"):
        g.H("heave", W10, heading)


def test_heading_one_turn_away_wraps_onto_the_grid():
    g = GridRAO.from_file(FIXTURE, RAOSource.ORCAFLEX)
    assert g.H("heave", W10, 360.0) == g.H("heave", W10, 0.0)
    assert g.H("heave", W10, 450.0) == g.H("heave", W10, 90.0)
    assert g.H("heave", W10, -270.0) == g.H("heave", W10, 90.0)


def test_grid_nodes_and_interior_still_resolve():
    g = GridRAO.from_file(FIXTURE, RAOSource.ORCAFLEX)
    W5 = 2.0 * np.pi / 5.0
    assert abs(g.H("heave", W5, 90.0)) == pytest.approx(0.45, abs=1e-9)
    assert abs(g.H("heave", W10, 90.0)) == pytest.approx(0.85, abs=1e-9)
    mid = 0.5 * (W10 + W5)
    assert abs(g.H("heave", mid, 0.0)) == pytest.approx(
        abs(0.5 * (0.80 * np.exp(1j * np.radians(30.0)) + 0.40 * np.exp(1j * np.radians(60.0)))),
        abs=1e-12)


@pytest.mark.parametrize("bad", [True, False, np.bool_(True), "1", "", None, [], 10**400,
                                  np.timedelta64(1, "s"), np.ma.masked])
def test_grid_rejects_non_numeric_coordinates(bad):
    g = GridRAO.from_file(FIXTURE, RAOSource.ORCAFLEX)
    with pytest.raises(ValueError, match="frequency"):
        g.H("heave", bad)
    with pytest.raises(ValueError, match="heading"):
        g.H("heave", W10, bad)


def test_each_grid_end_has_its_own_relative_tolerance():
    g = GridRAO.from_file(FIXTURE, RAOSource.ORCAFLEX)
    assert g.H("heave", W10 * (1 - 5e-10)) == g.H("heave", W10)
    with pytest.raises(ValueError, match="frequency"):
        g.H("heave", W10 * (1 - 1.5e-9))
    with pytest.raises(ValueError, match="heading"):
        g.H("heave", W10, -1e-10)


@pytest.mark.parametrize("axis", [[], [0, float("inf")], [-1]])
def test_invalid_frequency_grid_is_refused(axis):
    from types import SimpleNamespace

    values = np.ones((len(axis), 1))
    grid = SimpleNamespace(frequencies=axis, headings=[0],
                           get_dof_data=lambda _: SimpleNamespace(amplitude=values, phase=values))
    with pytest.raises(ValueError, match="frequenc"):
        GridRAO(grid, RAOSource.CANONICAL)
