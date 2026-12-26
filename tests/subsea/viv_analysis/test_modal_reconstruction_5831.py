"""Modal strain reconstruction (issue #5831, step 2): synthetic known-answer tests.

All numbers here are synthetic. A riser with known modal amplitudes is sampled
at sensor positions, noise is added, the strain is reconstructed, and the error
is checked at positions that were not in the fit.
"""

from collections import UserList, deque

import numpy as np
import pytest

from digitalmodel.subsea.viv_analysis.modal_reconstruction import (
    held_out_strain_error,
    modal_curvature,
    MAX_MODE,
    reconstruct_strain,
)
from digitalmodel.subsea.viv_analysis.models import BoundaryCondition

LENGTH = 100.0  # m, synthetic
RADIUS = 0.05  # m, synthetic
MODES = list(range(1, 9))


def _true_strain(x, q):
    return RADIUS * modal_curvature(x, LENGTH, MODES) @ q


def _layout(rng, n_fit=24, n_held=8):
    x_fit = np.sort(rng.uniform(0.02 * LENGTH, 0.98 * LENGTH, n_fit))
    x_held = np.sort(rng.uniform(0.02 * LENGTH, 0.98 * LENGTH, n_held))
    return x_fit, x_held


def test_curvature_matches_sine_mode_second_derivative():
    x = np.array([10.0, 25.0, 50.0])
    k = 3 * np.pi / LENGTH
    got = modal_curvature(x, LENGTH, [3])[:, 0]
    assert got == pytest.approx(-(k**2) * np.sin(k * x), rel=1e-12)
    # Tension-controlled risers use the same sinusoidal modes.
    tc = modal_curvature(x, LENGTH, [3], BoundaryCondition.TENSION_CONTROLLED)[:, 0]
    assert tc == pytest.approx(got, rel=1e-12)


def test_noise_free_fit_recovers_known_amplitudes_exactly():
    rng = np.random.default_rng(5831)
    q = rng.uniform(-0.05, 0.05, len(MODES))
    x_fit, x_held = _layout(rng)
    fit = reconstruct_strain(x_fit, _true_strain(x_fit, q), LENGTH, RADIUS, MODES, output_x=x_held)
    assert fit.modal_amplitudes == pytest.approx(q, rel=1e-9, abs=1e-12)
    assert fit.strain == pytest.approx(_true_strain(x_held, q), rel=1e-9, abs=1e-15)
    assert fit.sensor_residual_rms < 1e-15


def test_noisy_fit_error_at_held_out_positions_is_small():
    rng = np.random.default_rng(5831)
    q = rng.uniform(-0.05, 0.05, len(MODES))
    x_fit, x_held = _layout(rng)
    clean = _true_strain(x_fit, q)
    noise_level = 0.02 * np.sqrt(np.mean(clean**2))  # 2 % of RMS strain
    measured = clean + rng.normal(0.0, noise_level, clean.size)

    fit = reconstruct_strain(x_fit, measured, LENGTH, RADIUS, MODES, output_x=x_held)
    truth = _true_strain(x_held, q)
    rel = np.sqrt(np.mean((fit.strain - truth) ** 2)) / np.sqrt(np.mean(truth**2))
    # Least squares averages the noise: error at held-out points stays near the
    # noise level, far below a no-fit (zero-strain) prediction of 100 %.
    assert rel < 0.02
    assert fit.sensor_residual_rms == pytest.approx(noise_level, rel=0.5)


def test_time_series_fit_and_held_out_sensor_error():
    rng = np.random.default_rng(31)
    n_sensors, n_times = 30, 400
    x = np.sort(rng.uniform(0.02 * LENGTH, 0.98 * LENGTH, n_sensors))
    t = np.linspace(0.0, 20.0, n_times)
    amp = rng.uniform(0.005, 0.05, len(MODES))
    freq = 0.2 * np.array(MODES, dtype=float)
    phase = rng.uniform(0, 2 * np.pi, len(MODES))
    q_t = amp[:, None] * np.sin(2 * np.pi * freq[:, None] * t[None, :] + phase[:, None])
    clean = RADIUS * modal_curvature(x, LENGTH, MODES) @ q_t
    measured = clean + rng.normal(0.0, 0.02 * np.sqrt(np.mean(clean**2)), clean.shape)

    fit = reconstruct_strain(x, measured, LENGTH, RADIUS, MODES)
    assert fit.modal_amplitudes.shape == (len(MODES), n_times)
    assert fit.strain.shape == (201, n_times)
    assert fit.x[0] == 0.0 and fit.x[-1] == LENGTH

    held = [3, 11, 19, 27]
    err = held_out_strain_error(x, measured, held, LENGTH, RADIUS, MODES)
    assert err["relative_rms_error"] < 0.04
    assert err["rms_measured"] > 0.0


def test_too_few_sensors_is_refused():
    with pytest.raises(ValueError, match="cannot be fitted"):
        reconstruct_strain([10.0, 20.0], [1e-4, 2e-4], LENGTH, RADIUS, [1, 2, 3])


def test_sensors_on_mode_nodes_are_refused():
    # Every sensor at a node of mode 2 (x = L/2) and the ends: mode 2 is unseen.
    x = [0.0, LENGTH / 2, LENGTH, LENGTH / 2]
    with pytest.raises(ValueError, match="node"):
        reconstruct_strain(x, [0.0, 1e-4, 0.0, 1e-4], LENGTH, RADIUS, [1, 2])


def test_unsupported_boundary_and_bad_inputs():
    with pytest.raises(ValueError, match="pinned-pinned"):
        modal_curvature([1.0], LENGTH, [1], BoundaryCondition.CANTILEVER)
    with pytest.raises(ValueError, match="within"):
        reconstruct_strain([-1.0, 5.0], [0.0, 0.0], LENGTH, RADIUS, [1])
    with pytest.raises(ValueError, match="shape"):
        reconstruct_strain([1.0, 5.0], [0.0, 0.0, 0.0], LENGTH, RADIUS, [1])
    with pytest.raises(ValueError, match="repeat"):
        reconstruct_strain([1.0, 5.0], [0.0, 0.0], LENGTH, RADIUS, [1, 1])


def test_single_mode_with_every_sensor_on_its_node_is_refused():
    # Mode 2 has a node at L/2: sin(2 pi * 50 / 100) evaluates to about -3.2e-16,
    # so the one-column matrix has condition number 1 but sees nothing.
    with pytest.raises(ValueError, match="node"):
        reconstruct_strain([LENGTH / 2], [1e-4], LENGTH, RADIUS, [2], output_x=[25.0])


def test_unseen_mode_is_refused_even_without_a_condition_limit():
    # x = 0 is a node of every mode: an exactly zero matrix.
    with pytest.raises(ValueError, match="node"):
        reconstruct_strain([0.0], [1e-4], LENGTH, RADIUS, [1], max_condition=np.inf)


def test_rank_loss_is_refused_independently_of_the_condition_limit():
    # Two sensors at the same position see modes 1 and 3 identically: rank 1.
    with pytest.raises(ValueError, match="cannot separate"):
        reconstruct_strain([30.0, 30.0], [1e-4, 1e-4], LENGTH, RADIUS, [1, 3], max_condition=np.inf)


def test_empty_time_axis_is_refused():
    with pytest.raises(ValueError, match="time"):
        reconstruct_strain([10.0, 20.0], np.zeros((2, 0)), LENGTH, RADIUS, [1])


@pytest.mark.parametrize(
    "sensor_x, measured, held_out, match",
    [
        # Three readings for two sensors: the third must not be dropped silently.
        ([25.0, 75.0], [1e-4, 1e-4, 1e-3], [1], "shape"),
        # A fractional index must not be truncated to sensor 0.
        ([25.0, 75.0], [1e-4, 1e-4], [-0.5], "integer"),
        ([25.0, 75.0], [1e-4, 1e-4], [0.5], "integer"),
        # A NaN on the held-out row must not bypass the finite check.
        ([25.0, 75.0], [1e-4, np.nan], [1], "finite"),
        # Empty time axis.
        ([25.0, 75.0], np.zeros((2, 0)), [1], "time"),
        # Sensor outside the span.
        ([25.0, 175.0], [1e-4, 1e-4], [1], "within"),
    ],
)
def test_held_out_validates_the_complete_input(sensor_x, measured, held_out, match):
    with pytest.raises(ValueError, match=match):
        held_out_strain_error(sensor_x, measured, held_out, LENGTH, RADIUS, [1])


# Round 2 point 1: for odd n, sin(n pi - theta) = sin(theta), so sensors at x and
# L - x give identical rows for odd modes. Sine rounding leaves the smallest
# antinode-scaled singular value just above NumPy's default rank threshold.
_MODE1_ONLY = -RADIUS * 0.05 * (np.pi / LENGTH) ** 2 * np.sin(np.pi * 5.0 / LENGTH)
_MIRROR_ODD_LAYOUTS = [
    ([5.0, 95.0], [_MODE1_ONLY, _MODE1_ONLY], [1, 3]),
    ([15.0, 85.0], [1e-4, -1e-4], [3, 7]),
]


@pytest.mark.parametrize("sensor_x, measured, modes", _MIRROR_ODD_LAYOUTS)
def test_mirror_sensors_with_odd_modes_are_refused(sensor_x, measured, modes):
    with pytest.raises(ValueError, match="cannot separate"):
        reconstruct_strain(sensor_x, measured, LENGTH, RADIUS, modes, output_x=[50.0], max_condition=np.inf)


@pytest.mark.parametrize("sensor_x, measured, modes", _MIRROR_ODD_LAYOUTS[:1])
def test_solver_rank_is_checked_too(monkeypatch, sensor_x, measured, modes):
    # Switch off the layout rank check: the rank that lstsq reports must still stop the fit.
    import digitalmodel.subsea.viv_analysis.modal_reconstruction as mr

    monkeypatch.setattr(mr, "_layout_rank_tolerance", lambda shapes, args: 0.0)
    with pytest.raises(ValueError, match="solver rank"):
        reconstruct_strain(sensor_x, measured, LENGTH, RADIUS, modes, output_x=[50.0], max_condition=np.inf)


# Round 4 review, point 1: masked or complex held-out strain must not score 0.
# sin(pi/4) = sin(3 pi/4), so a one-mode fit on the 25 m sensor predicts the 75 m
# reading exactly; dropping the bad sample would report a perfect score.
@pytest.mark.parametrize(
    "measured",
    [
        np.ma.array([1e-4, 1e-4], mask=[False, True]),
        np.array([1e-4, complex(1e-4, np.nan)]),
        np.array([1e-4, complex(1e-4, 1e-6)]),
    ],
    ids=["masked", "complex-nan", "complex-finite"],
)
def test_masked_or_complex_strain_is_refused(measured):
    with pytest.raises(ValueError, match="masked|complex"):
        held_out_strain_error([25, 75], measured, [1], LENGTH, RADIUS, [1])
    with pytest.raises(ValueError, match="masked|complex"):
        reconstruct_strain([25, 75], measured, LENGTH, RADIUS, [1])


def test_unmasked_masked_array_is_accepted():
    plain = held_out_strain_error([25, 75], [1e-4, 1e-4], [1], LENGTH, RADIUS, [1])
    masked = held_out_strain_error([25, 75], np.ma.array([1e-4, 1e-4], mask=False), [1], LENGTH, RADIUS, [1])
    assert masked == plain


# Round 4 review, point 2: indices and modes must not be narrowed before the
# bounds check. Windows NumPy 1.x has a 32-bit default int; the module-level
# ``int`` patch reproduces that cast on any platform.
def test_out_of_range_index_does_not_wrap_on_32_bit_default_int(monkeypatch):
    import digitalmodel.subsea.viv_analysis.modal_reconstruction as mr

    monkeypatch.setattr(mr, "int", np.int32, raising=False)
    n = 2**32 + 1  # wraps to 1 in int32
    with pytest.raises(ValueError, match="held_out indices"):
        held_out_strain_error([25, 75], [1e-4, 1e-4], np.array([n], dtype=np.int64), LENGTH, RADIUS, [1])


@pytest.mark.parametrize("modes", [np.array([2**63 + 1], dtype=np.uint64), [2.0**63], [2**64]])
def test_unrepresentable_mode_number_is_refused(modes):
    with pytest.raises(ValueError, match="mode numbers"):
        modal_curvature([50], LENGTH, modes)


# Round 5 review, point 1: masks inside a list of rows and NumPy complex scalars
# in an object array must not be lost before the check. Both held-out samples
# are bad; sin(pi/4) = sin(3 pi/4), so losing the bad part would score 0.0.
_MASKED_ROWS = list(np.ma.array([[1e-4], [1e-4]], mask=[[False], [True]]))
_OBJECT_COMPLEX = np.array([np.float32(1e-4), np.complex64(complex(1e-4, np.nan))], dtype=object)


@pytest.mark.parametrize("measured", [_MASKED_ROWS, _OBJECT_COMPLEX], ids=["masked-rows", "object-complex64"])
def test_nested_mask_or_numpy_complex_strain_is_refused(measured):
    with pytest.raises(ValueError, match="measured_strain"):
        held_out_strain_error([25, 75], measured, [1], LENGTH, RADIUS, [1])
    with pytest.raises(ValueError, match="measured_strain"):
        reconstruct_strain([25, 75], measured, LENGTH, RADIUS, [1])


# Round 5 review, point 2: a missing index, a missing position or a complex
# position must not pick a valid hold-out.
@pytest.mark.parametrize(
    "sensor_x, held_out, match",
    [
        ([25, 75], np.ma.array([1], mask=True), "held_out"),
        (np.ma.array([25, 75], mask=[False, True]), [1], "sensor_x"),
        (np.array([25, complex(75, np.nan)]), [1], "sensor_x"),
    ],
    ids=["masked-index", "masked-position", "complex-position"],
)
def test_missing_index_or_bad_position_is_refused(sensor_x, held_out, match):
    with pytest.raises(ValueError, match=match):
        held_out_strain_error(sensor_x, [1e-4, 1e-4], held_out, LENGTH, RADIUS, [1])


# Round 5 review, point 3: mode numbers above MAX_MODE are refused before any
# promotion (mixed uint64 + int64 becomes float64 and rounds 2**53 + 3 up) and
# before float64 phase loss (sin(2**52 pi) evaluates far from 0).
@pytest.mark.parametrize(
    "modes",
    [[np.uint64(2**53 + 3), np.int64(1)], [2**53], [MAX_MODE + 1]],
    ids=["mixed-uint64-int64", "two-to-53", "just-above-cap"],
)
def test_mode_numbers_above_the_cap_are_refused(modes):
    with pytest.raises(ValueError, match="mode numbers"):
        modal_curvature([50], LENGTH, modes)
    with pytest.raises(ValueError, match="mode numbers"):
        reconstruct_strain([50 / 2**53], [1e-4], LENGTH, RADIUS, modes[:1], output_x=[50])


def test_mode_at_the_cap_is_accurate():
    # MAX_MODE = 10000 = 0 mod 4: sin(n pi / 2) = 0 at midspan; n + 1 = 1 mod 4 gives 1.
    # The phase n pi is at most 31416, so its rounding (about 2 eps x 31416 = 1.4e-11)
    # stays far below the 1e-6 node threshold.
    got = modal_curvature([50], LENGTH, [MAX_MODE - 3, MAX_MODE])
    n = MAX_MODE - 3  # 9997 = 1 mod 4
    assert got[0, 0] == pytest.approx(-((n * np.pi / LENGTH) ** 2), rel=1e-10)
    assert abs(got[0, 1]) < 1e-10 * (MAX_MODE * np.pi / LENGTH) ** 2


# Round 6 review, point 1: masked rows inside a deque or UserList must not lose
# their mask. Any other container the check cannot walk (set, iterator) is
# refused rather than converted.
_ROWS = np.ma.array([[1e-4], [1e-4]], mask=[[False], [True]])


@pytest.mark.parametrize(
    "measured",
    [deque(_ROWS), UserList(_ROWS), iter([1e-4, 1e-4])],
    ids=["deque-masked-rows", "userlist-masked-rows", "iterator"],
)
def test_masked_rows_in_any_sequence_are_refused(measured):
    with pytest.raises(ValueError, match="measured_strain"):
        held_out_strain_error([25, 75], measured, [1], LENGTH, RADIUS, [1])


@pytest.mark.parametrize("make", [deque, UserList], ids=["deque", "userlist"])
def test_masked_rows_in_any_sequence_are_refused_by_the_fit(make):
    with pytest.raises(ValueError, match="measured_strain"):
        reconstruct_strain([25, 75], make(_ROWS), LENGTH, RADIUS, [1])


def test_plain_deque_is_accepted():
    plain = held_out_strain_error([25, 75], deque([1e-4, 1e-4]), [1], LENGTH, RADIUS, [1])
    assert plain == held_out_strain_error([25, 75], [1e-4, 1e-4], [1], LENGTH, RADIUS, [1])


# Round 6 review, point 2: a complex length or radius (NaN imaginary part) must
# raise, not be cut to its real part by float().
_NAN_J = complex(0.0, np.nan)


@pytest.mark.parametrize(
    "length, radius, match",
    [
        (np.complex128(LENGTH + _NAN_J), RADIUS, "length"),
        (LENGTH, np.complex128(RADIUS + _NAN_J), "strain_radius"),
        (complex(LENGTH, 0.0), RADIUS, "length"),
        (np.ma.masked_array(LENGTH, mask=True), RADIUS, "length"),
    ],
    ids=["complex-length", "complex-radius", "python-complex-length", "masked-length"],
)
def test_length_and_radius_must_be_real_scalars(length, radius, match):
    with pytest.raises(ValueError, match=match):
        held_out_strain_error([25, 75], [1e-4, 1e-4], [1], length, radius, [1])
    with pytest.raises(ValueError, match=match):
        reconstruct_strain([50], [1e-4], length, radius, [1])


# R6.1: Booleans mixed with integers were promoted to [0, 0, 1, 0] and scored
# sensors 0 and 1 instead of refusing. Every Boolean element is refused.
@pytest.mark.parametrize(
    "held_out",
    [
        [np.bool_(False), 0, np.bool_(True), np.bool_(False)],
        [False, 0, True, False],
        [1, True],
        np.bool_(True),
        True,
        [np.array([True]), 1],
        [False, False, True, False],
    ],
    ids=["numpy-bool-mixed", "python-bool-mixed", "one-bool", "numpy-bool-scalar", "python-bool-scalar",
         "bool-array-in-list", "all-bool"],
)
def test_boolean_held_out_elements_are_refused(held_out):
    x = [25, 75, 0, 50]
    y = [1e-4, 1e-4, 1e-3, np.sqrt(2) * 1e-4]
    with pytest.raises(ValueError, match="held_out"):
        held_out_strain_error(x, y, held_out, LENGTH, 0.05, [1])


def test_integer_held_out_still_scores_the_named_sensor():
    x = [25, 75, 0, 50]
    y = [1e-4, 1e-4, 1e-3, np.sqrt(2) * 1e-4]
    err = held_out_strain_error(x, y, [2], LENGTH, 0.05, [1])
    # Prediction at 0 m is zero, so the error equals the 1e-3 reading: 100 %.
    assert err["rms_error"] == pytest.approx(1e-3, rel=1e-12)
    assert err["rms_measured"] == pytest.approx(1e-3, rel=1e-12)
