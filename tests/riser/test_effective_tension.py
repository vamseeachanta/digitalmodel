"""Hand checks for a vertical, pressure-loaded pipe. Inputs are SI."""

from math import inf, nan, pi, sqrt

import pytest

from digitalmodel.riser.effective_tension import (
    Pipe,
    Station,
    buckling_screen,
    tension_profile,
)


def test_sparks_uses_bore_and_displaced_areas_once():
    # Radii 1 and 2 m enclose pi and 4*pi m2. Wall area is neither.
    pipe = Pipe(inner_diameter_m=2, outer_diameter_m=4)
    assert pipe.effective_tension_n(100, 12, 2) == pytest.approx(100 - 4 * pi)
    assert pipe.effective_tension_n(100, 0, 2) == pytest.approx(100 + 8 * pi)
    assert pipe.effective_tension_n(100, 12, 0) == pytest.approx(100 - 12 * pi)


def test_closed_ends_pressure_thrust_changes_true_tension():
    pipe = Pipe(2, 4)
    assert pipe.effective_tension_n(100 + 12 * pi - 8 * pi, 12, 2) == pytest.approx(100)


@pytest.mark.parametrize("pressures", [(nan, 0), (0, inf)])
def test_invalid_pressure(pressures):
    with pytest.raises(ValueError):
        Pipe(2, 4).effective_tension_n(100, *pressures)


def test_two_varying_pressures_and_wall_force_give_interior_neutral_depth():
    # At 10 m: (30 - 10 + 4)pi N. At 40 m: (22 - 46 + 12)pi N.
    stations = [Station(10, 30 * pi, 10, 1), Station(40, 22 * pi, 46, 3)]
    result = tension_profile(Pipe(2, 4), stations)
    assert result.effective_tensions_n == pytest.approx([24 * pi, -12 * pi])
    assert result.neutral_intervals_m[0] == pytest.approx((30, 30))
    assert len(result.neutral_intervals_m) == 1


@pytest.mark.parametrize(
    ("forces", "expected"),
    [
        ([10, -10, 10], ((0.5, 0.5), (1.5, 1.5))),
        ([0, -10, 0], ((0, 0), (2, 2))),
        ([10, 0, 10], ((1, 1),)),
        ([0, 0, 0, 10], ((0, 2),)),
        ([10, 10], ()),
        ([-10, -20], ()),
    ],
)
def test_neutral_points_and_contiguous_intervals(forces, expected):
    stations = [Station(z, force, 0, 0) for z, force in enumerate(forces)]
    assert tension_profile(Pipe(2, 4), stations).neutral_intervals_m == expected


def mode_screen(force, conduit=4.02):
    # I = pi*(4**4 - 2**4)/64 = 15*pi/4. Choose E to give EI=10,000.
    return buckling_screen(
        Pipe(2, 4),
        effective_tension_n=force,
        youngs_modulus_pa=40000 / (15 * pi),
        conduit_id_m=conduit,
        effective_length_m=pi,
        helical_pitch_m=pi,
    )


def test_pinned_half_wave_and_periodic_full_turn_hand_check():
    modes = mode_screen(-80000)
    assert modes.sinusoidal_critical_n == pytest.approx(10000)
    assert modes.helical_critical_n == pytest.approx(40000)
    assert modes.sinusoidal_onset_reached and modes.helical_onset_reached
    assert modes.developed_pitch_m == pytest.approx(pi)
    assert modes.radial_clearance_m == pytest.approx(0.01)


@pytest.mark.parametrize(
    ("force", "sinusoidal", "helical"),
    [
        (10000, False, False),
        (0, False, False),
        (-9999, False, False),
        (-10001, True, False),
        (-39999, True, False),
        (-40001, True, True),
    ],
)
def test_mode_comparisons_use_positive_compression(force, sinusoidal, helical):
    modes = mode_screen(force)
    assert modes.sinusoidal_onset_reached is sinusoidal
    assert modes.helical_onset_reached is helical
    if force >= 0:
        assert modes.developed_pitch_m is None


def test_clearance_changes_wall_offset_but_not_linear_onset():
    narrow, wide = mode_screen(-80000), mode_screen(-80000, conduit=4.04)
    assert wide.radial_clearance_m == pytest.approx(2 * narrow.radial_clearance_m)
    assert wide.helical_critical_n == narrow.helical_critical_n
    assert wide.developed_pitch_m == narrow.developed_pitch_m


def test_developed_helix_at_quarter_pitch():
    modes = mode_screen(-80000)
    assert modes.wall_contact_offset_m(pi / 4) == pytest.approx((0, 0.01))
    with pytest.raises(ValueError):
        mode_screen(0).wall_contact_offset_m(0)


def test_marginal_equality_counts_as_onset():
    reference = mode_screen(0)
    assert mode_screen(-reference.sinusoidal_critical_n).sinusoidal_onset_reached
    assert mode_screen(-reference.helical_critical_n).helical_onset_reached


def test_flow_pressure_case_at_prescribed_true_tension():
    pipe = Pipe(0.100, 0.120)
    low, high = [pipe.effective_tension_n(100000, p, 1e6) for p in (1e6, 20e6)]
    assert low == pytest.approx(100000 + 1100 * pi)
    assert high == pytest.approx(100000 - 46400 * pi)
    modes = buckling_screen(
        pipe,
        effective_tension_n=high,
        youngs_modulus_pa=200e9,
        conduit_id_m=0.200,
        effective_length_m=40,
        helical_pitch_m=40,
    )
    assert modes.helical_onset_reached
    assert modes.radial_clearance_m == pytest.approx(0.040)
    # I = 0.00010736*pi/64 m4, hence EI = 335500*pi N m2.
    assert modes.developed_pitch_m == pytest.approx(
        2 * pi * sqrt(2 * 335500 * pi / (-high))
    )


@pytest.mark.parametrize("diameters", [(0, 1), (1, 1), (2, 1), (nan, 2), (1, inf)])
def test_invalid_pipe(diameters):
    with pytest.raises(ValueError):
        Pipe(*diameters)


@pytest.mark.parametrize(
    "stations",
    [
        [],
        [Station(0, 1, 0, 0)],
        [Station(0, 1, 0, 0)] * 2,
        [Station(2, 1, 0, 0), Station(1, 1, 0, 0)],
        [Station(-1, 1, 0, 0), Station(0, 1, 0, 0)],
        [Station(0, nan, 0, 0), Station(1, 1, 0, 0)],
    ],
)
def test_invalid_profile(stations):
    with pytest.raises(ValueError):
        tension_profile(Pipe(2, 4), stations)


@pytest.mark.parametrize(
    ("key", "value"),
    [
        ("conduit_id_m", 4),
        ("conduit_id_m", 3),
        ("effective_length_m", 0),
        ("helical_pitch_m", nan),
        ("youngs_modulus_pa", -1),
        ("effective_tension_n", inf),
    ],
)
def test_invalid_buckling_inputs(key, value):
    kwargs = dict(
        effective_tension_n=-1000,
        youngs_modulus_pa=100,
        conduit_id_m=5,
        effective_length_m=10,
        helical_pitch_m=12,
    )
    kwargs[key] = value
    with pytest.raises(ValueError):
        buckling_screen(Pipe(2, 4), **kwargs)


def test_wall_contact_helix_quarter_pitch_and_invalid_distance():
    # OD 4 m in a 4.02 m conduit leaves a = 0.01 m. The developed pitch is
    # H = 2*pi*sqrt(2*EI/C) (Lubinski, Althouse & Logan 1962); a quarter of it
    # turns the axis from +x to +y, half of it to -x.
    screen = mode_screen(-200)
    quarter = screen.developed_pitch_m / 4
    assert screen.radial_clearance_m == pytest.approx(0.01)
    assert screen.wall_contact_offset_m(0) == pytest.approx((0.01, 0.0), abs=1e-15)
    assert screen.wall_contact_offset_m(quarter) == pytest.approx((0.0, 0.01), abs=1e-15)
    assert screen.wall_contact_offset_m(2 * quarter) == pytest.approx((-0.01, 0.0), abs=1e-15)
    for distance in (nan, inf):
        with pytest.raises(ValueError, match="Axial distance"):
            screen.wall_contact_offset_m(distance)


def test_neutral_pressure_balance():
    # Sparks (1984), wall force = Pi Ai - Pe Ao.
    pipe = Pipe(0.10, 0.12)
    wall = 20e6 * (pi * 0.10**2 / 4) - 1e6 * (pi * 0.12**2 / 4)
    stations = [Station(z, wall, 20e6, 1e6) for z in (100, 200)]
    assert tension_profile(pipe, stations).neutral_intervals_m == ((100, 200),)
    assert pipe.effective_tension_n(wall + 1e-6, 20e6, 1e6) > 0
