"""Whole-hull checks at a prescribed frequency, including published comparisons."""

import math

import pytest

from digitalmodel.citations.schema import CitationResolutionError
from digitalmodel.hydrodynamics import roll_damping_components as rc
from digitalmodel.hydrodynamics.roll_damping_benchmarks import AMBER, verdict


def _ship(**changes):
    # Chakrabarti (2001), p. 928. The paper omits the offsets and C_M.
    # Use a representative full midsection and tapered ends. The stations
    # only affect the strip calculation, for which no agreement is assumed.
    params = dict(
        rho=1000,
        nu=1e-6,
        length=1.75,
        beam=0.254,
        draft=0.095,
        block_coefficient=0.571,
        midship_coefficient=0.98,
        kg=0.095,
        omega=1,
        amplitude=math.radians(10),
        wave_damping=0.0009562,
        bilge_keel_breadth=0.0045,
        bilge_keel_length=0.25 * 1.75,
        sections=[
            rc.HullSection(0, 0.1, 0.095, 0.7),
            rc.HullSection(0.875, 0.254, 0.095, 0.98),
            rc.HullSection(1.75, 0.08, 0.095, 0.6),
        ],
    )
    params.update(changes)
    return rc.hull_roll_damping(**params)


def test_ship_wave_and_bilge_keel_against_chakrabarti():
    """Chakrabarti (2001), p. 928 and Fig. 4 p. 929, zero speed.

    Approximate graph check only. As in the existing reproduction study
    use twice box inertia. Frequency cancels in the keel damping ratio.
    """
    ship = _ship()
    assert ship.wave == 0.0009562
    mass = 1000 * 1.75 * 0.254 * 0.095 * 0.571
    inertia = 2 * mass * (0.254**2 + 0.095**2) / 12
    assert 100 * ship.bilge_keel / (2 * inertia) == pytest.approx(2.1, rel=0.1)
    # Individual terms evaluated from eqs. 47–60 with the assumed C_M.
    assert 100 * ship.bilge_keel_normal / (2 * inertia) == pytest.approx(
        0.56242, abs=1e-5
    )
    assert 100 * ship.bilge_keel_hull_pressure / (2 * inertia) == pytest.approx(
        1.60686, abs=1e-5
    )
    assert ship.bilge_keel == pytest.approx(
        ship.bilge_keel_normal + ship.bilge_keel_hull_pressure
    )
    assert not ship.flags
    assert any("sectional eddy" in c.section for c in ship.citations)


def test_ship_at_speed_against_seaway_example():
    """Journée (2001), User Manual of SEAWAY 4.19, report 1212a.

    Hydrostatics p. 80 and roll factors p. 86 at 20 knots. Use the published
    mass and total roll gyradius. The viscosity is assumed. Compare friction
    to the printed precision. Lift differs by 14% between formulations, so
    also check the implemented eqs. 37–38 independently below.
    """
    omega = math.tau / 17.033
    speed = 20 * 1852 / 3600
    critical = 2 * omega * 24698e3 * 8.395**2
    parts = _ship(
        rho=1025,
        nu=1.19e-6,
        length=175,
        beam=25.4,
        draft=9.5,
        kg=9.55,
        midship_coefficient=0.9676,
        block_coefficient=0.5706,
        amplitude=math.radians(5),
        omega=omega,
        speed=speed,
        wave_damping=0.0021 * critical,
        bilge_keel_length=43.75,
        bilge_keel_breadth=0.45,
        # Representative strips suffice for the two whole-hull terms.
        sections=[rc.HullSection(x, 25.4, 9.5, 0.9676) for x in (0, 175)],
    )
    assert parts.friction / critical == pytest.approx(0.0006, abs=0.00005)
    # The repository grades a 10–25% gap from a printed value as amber.
    comparison = verdict("printed_table_value", parts.lift / critical, 0.0432)
    assert comparison["colour"] == AMBER
    assert comparison["deviation_pct"] == pytest.approx(-14.0, abs=0.1)
    kn = 2 * math.pi * 9.5 / 175 + 0.1 * (4.1 * 25.4 / 175 - 0.045)
    og_d = -0.05 / 9.5
    lift = 0.075 * 1025 * speed * 175 * 9.5**3 * kn * (1 - 2.8 * og_d + 4.667 * og_d**2)
    assert parts.lift == pytest.approx(lift)
    assert parts.wave / critical == pytest.approx(0.0021)


def test_strip_integral_and_speed_factor_are_applied_once():
    parts = _ship(speed=0.7)
    end, mid, bow = [
        rc.eddy_damping_section(1000, b, 0.095, sigma, 0, None, math.radians(10), 1)
        for b, sigma in [(0.1, 0.7), (0.254, 0.98), (0.08, 0.6)]
    ]
    assert parts.eddy == pytest.approx(
        0.875 * (end + 2 * mid + bow) / 2 * (0.1**2 / 1.01)
    )
    assert parts.wave == 0.0009562


@pytest.mark.parametrize("scale", [0.5, 2.0])
def test_station_volume_mismatch_is_flagged(scale):
    sections = [
        rc.HullSection(0, 0.1 * scale, 0.095, 0.7),
        rc.HullSection(0.875, 0.254 * scale, 0.095, 0.98),
        rc.HullSection(1.75, 0.08 * scale, 0.095, 0.6),
    ]
    parts = _ship(sections=sections)
    assert rc.FLAG_STATION_VOLUME_MISMATCH in parts.flags


def test_station_volume_flag_uses_ten_percent_tolerance():
    # Bracket the 10% tolerance with the same station volume.
    assert not _ship(block_coefficient=0.56).flags
    assert rc.FLAG_STATION_VOLUME_MISMATCH in _ship(block_coefficient=0.55).flags


@pytest.mark.parametrize(
    "changes",
    [
        {"wave_damping": -1},
        {"bilge_keel_length": 2},
        {"sections": []},
        {"sections": [rc.HullSection(x, 0.254, 0.095, 0.98) for x in (0, 1)]},
    ],
)
def test_reject_bad_hull_input(changes):
    with pytest.raises(rc.RollDampingComponentError):
        _ship(**changes)


def test_custom_citation_root_fails_closed(tmp_path):
    with pytest.raises(CitationResolutionError):
        _ship(citation_root=tmp_path)


def test_existing_zero_speed_wave_api_keeps_its_correction_and_source():
    """Chakrabarti (2001), eqs. 39–43, p. 925, for the legacy input only."""
    params = dict(
        rho=1025,
        nu=1.19e-6,
        length=100,
        beam=30,
        draft=5,
        kg=7,
        amplitude=0.1,
        omega=0.7,
        speed=3,
        citation_root=rc.BASIS_ROOT,
    )
    legacy = rc.barge_roll_damping(**params, wave_damping_zero_speed=1e6)
    assert legacy.wave == rc.wave_damping_forward_speed(1e6, 0.7, 5, 3)
    assert any("39-43" in c.section for c in legacy.citations)
    supplied = rc.hull_roll_damping(
        **params, block_coefficient=1, midship_coefficient=0.999, wave_damping=1e6
    )
    assert supplied.wave == 1e6
    assert not any("39-43" in c.section for c in supplied.citations)
