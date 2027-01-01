# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Contracts for solver-free configuration and excursion screening."""

import importlib
import math

import numpy as np
import pytest


def kernel():
    """Load the configuration adapter after asserting that it exists."""
    spec = importlib.util.find_spec("digitalmodel.riser_configuration_screen")
    assert spec is not None, "configuration screening adapter is missing"
    return importlib.import_module("digitalmodel.riser_configuration_screen.static")


def case(buoyancy=2.0):
    """Return assumed synthetic values, independent of earlier results."""
    return {
        "water_depth_m": 1500.0,
        "submerged_weight_n_m": 1000.0,
        "grounded_length_m": 500.0,
        "hangoff_angle_deg": 10.0,
        "sag_fraction": 0.1,
        "hog_fraction": 0.4,
        "buoyancy_factor": buoyancy,
    }


def test_buoyancy_changes_excursion_curvature():
    api = kernel()
    low = api.lazy_wave_offsets(case(1.5), [-50.0, 0.0, 50.0])
    high = api.lazy_wave_offsets(case(3.5), [-50.0, 0.0, 50.0])
    def spread(rows):
        values = [row["touchdown_curvature_per_m"] for row in rows]
        return max(values) - min(values)
    assert not math.isclose(spread(low), spread(high), rel_tol=1e-5)


def test_insufficient_buoyancy_is_not_mirrored():
    api = kernel()
    with pytest.raises(ValueError, match="buoyan"):
        api.lazy_wave_offsets(case(0.5), [-50.0, 0.0, 50.0])


def test_shapes_close_and_buoyancy_is_fixed_across_offsets():
    rows = kernel().lazy_wave_offsets(case(), [-50.0, 0.0, 50.0])
    for row in rows:
        assert abs(row["vertical_closure_error_m"]) < 1e-6
        assert abs(row["horizontal_closure_error_m"]) < 1e-6
        assert row["shape"][-1][2] == pytest.approx(0.0, abs=1e-6)
        assert row["buoyed_length_m"] == pytest.approx(rows[1]["buoyed_length_m"], abs=1e-6)
        assert row["buoyed_start_m"] == pytest.approx(rows[1]["buoyed_start_m"], abs=1e-6)


def test_scr_matches_independent_inextensible_catenary():
    api = kernel()
    row = api.scr_offsets(case(), [0.0])[0]
    angle = math.radians(10.0)
    a = 1500.0 * math.sin(angle) / (1.0 - math.sin(angle))
    length = math.sqrt(1500.0**2 + 2.0*a*1500.0)
    expected_span = a * math.asinh(length / a)
    assert row["horizontal_tension_n"] == pytest.approx(a*1000.0, rel=1e-7)
    assert row["suspended_length_m"] == pytest.approx(length, rel=1e-7)
    assert row["horizontal_span_m"] == pytest.approx(expected_span, rel=1e-7)
    assert row["top_angle_deg"] == pytest.approx(10.0, abs=1e-6)


def test_scr_shape_uses_material_arc_length():
    row = kernel().scr_offsets(case(), [0.0])[0]
    a = row["horizontal_tension_n"] / 1000.0
    for arc, x, _ in row["shape"]:
        length_from_touchdown = a * math.sinh((row["horizontal_span_m"] - x) / a)
        assert arc == pytest.approx(row["suspended_length_m"] - length_from_touchdown, abs=1e-6)


def test_cross_offset_preserves_buoyancy_and_closes():
    rows = kernel().lazy_wave_offsets(case(), [0.0, {"x_m": 0.0, "y_m": 50.0}])
    assert abs(rows[1]["horizontal_closure_error_m"]) < 1e-6
    assert rows[1]["buoyed_start_m"] == pytest.approx(rows[0]["buoyed_start_m"], abs=1e-6)
    assert rows[1]["horizontal_tension_n"] != rows[0]["horizontal_tension_n"]


def test_lazy_wave_zero_offset_matches_hand_catenaries():
    """Four uniform-weight catenaries with one horizontal force (E1-E3 of the basis).

    Hang-off 10 deg from vertical, w = 1000 N/m, buoyed net weight -1000 N/m
    (factor 2), sag at 150 m and hog at 600 m above the seabed.
    Drop to the sag d0 = 1350 m: a = d0*sin(q)/(1 - sin(q)), H = w*a and
    T_top = w*(a + d0). Equal weights split each rise in half: 225 m from the
    sag to the buoyancy start, 225 m to the hog, 300 m down to the buoyancy end
    and 300 m to touchdown. Each arc has length sqrt(d*(d + 2*a)).
    """
    row = kernel().lazy_wave_offsets(case(), [0.0])[0]
    sine = math.sin(math.radians(10.0))
    a = 1350.0 * sine / (1.0 - sine)

    def arc(drop):
        return math.sqrt(drop * (drop + 2.0 * a))

    def span(drop):
        return a * math.acosh(1.0 + drop / a)

    assert row["horizontal_tension_n"] == pytest.approx(1000.0 * a, rel=1e-7)
    assert row["top_tension_n"] == pytest.approx(1000.0 * (a + 1350.0), rel=1e-7)
    assert row["top_angle_deg"] == pytest.approx(10.0, abs=1e-6)
    assert row["buoyed_start_m"] == pytest.approx(arc(1350.0) + arc(225.0), rel=1e-7)
    assert row["buoyed_length_m"] == pytest.approx(arc(225.0) + arc(300.0), rel=1e-7)
    assert row["suspended_length_m"] == pytest.approx(
        arc(1350.0) + 2 * arc(225.0) + 2 * arc(300.0), rel=1e-7)
    assert row["horizontal_span_m"] == pytest.approx(
        span(1350.0) + 2 * span(225.0) + 2 * span(300.0), rel=1e-7)
    assert row["hog_clearance_m"] == pytest.approx(600.0, abs=1e-5)
    assert row["sag_radius_m"] == pytest.approx(a, rel=1e-7)
    assert row["hog_radius_m"] == pytest.approx(a, rel=1e-7)


def test_diagonal_excursion_uses_the_radial_span():
    # (span + x, y) with x = 30 m and y = 40 m against the equal radial change.
    api = kernel()
    base = api.scr_offsets(case(), [0.0])[0]
    span = base["horizontal_span_m"] + base["grounded_length_m"]
    radial = math.hypot(span + 30.0, 40.0) - span
    diagonal, straight = api.scr_offsets(case(), [{"x_m": 30.0, "y_m": 40.0}, radial])
    assert diagonal["horizontal_tension_n"] == pytest.approx(
        straight["horizontal_tension_n"], rel=1e-9)


@pytest.mark.parametrize("change, message", [
    ({"hangoff_angle_deg": 90.0}, "below 90"),
    ({"submerged_weight_n_m": 0.0}, "submerged_weight_n_m"),
    ({"grounded_length_m": float("nan")}, "grounded_length_m"),
])
def test_scr_rejects_inputs_without_a_catenary(change, message):
    with pytest.raises(ValueError, match=message):
        kernel().scr_offsets({**case(), **change}, [0.0])


@pytest.mark.parametrize("route", ["scr_offsets", "lazy_wave_offsets"])
def test_excursion_past_the_anchor_is_rejected(route):
    with pytest.raises(ValueError, match="excursion span"):
        getattr(kernel(), route)(case(), [-1.0e5])


def test_submerged_hog_emerges_during_excursion():
    data = dict(case(), hog_fraction=0.999)
    baseline = kernel().lazy_wave_offsets(data, [0])[0]
    assert baseline["hog_clearance_m"] == pytest.approx(1498.5)
    with pytest.raises(ValueError, match="excursion hog"):
        kernel().lazy_wave_offsets(data, [-10])


def test_static_boolean_weight():
    with pytest.raises(ValueError, match="submerged_weight_n_m"):
        kernel().scr_offsets(dict(case(), submerged_weight_n_m=True), [0])


def test_near_surface_fit_keeps_trial_crests_submerged(monkeypatch):
    api = kernel()
    original = api.LazyWaveConfiguration

    def submerged(**inputs):
        assert inputs["hog_bend_above_seabed"] < inputs["vertical_distance"]
        return original(**inputs)

    monkeypatch.setattr(api, "LazyWaveConfiguration", submerged)
    data = dict(case(), hog_fraction=1 - 5e-9)
    baseline, moved = api.lazy_wave_offsets(data, [0, 10])
    assert moved["hog_clearance_m"] < baseline["hog_clearance_m"] < data["water_depth_m"]


def test_lazy_wave_rejects_complex_measurements_before_float_conversion():
    api = kernel()
    for name, value in case().items():
        with pytest.raises(ValueError, match=name):
            api.lazy_wave_offsets({**case(), name: np.complex128(value)}, [0])
    bad = np.complex128(0)
    for offsets in ([bad, 0, 0], [0, bad, 0], [0, 0, {"x_m": 0, "y_m": bad}]):
        with pytest.raises(ValueError, match="offsets_m"):
            api.lazy_wave_offsets(case(), offsets)
