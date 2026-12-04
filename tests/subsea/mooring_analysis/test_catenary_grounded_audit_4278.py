"""Regression tests for digitalmodel #4278 items 4, 6 and 61.

Grounded inextensible catenary (General Physics I, section 19.3, as cited in
catenary.py): s^2 = z^2 + 2az, x = a*acosh(1 + z/a), T_top = H + w*z, and the
grounded reach X = L - s + x. Oracles are evaluated in the test.
"""

from math import acosh, sqrt

import pytest

from digitalmodel.subsea.mooring_analysis.catenary import CatenaryAnalyzer
from digitalmodel.subsea.mooring_analysis.models import LineType, MooringLineProperties

G = 9.81  # CatenaryAnalyzer.g


def _line(length, weight_water=1000.0):
    # weight_water 1000 kg/m gives w = 9.81 kN/m.
    return MooringLineProperties(
        line_type=LineType.CHAIN, length=length, diameter=100.0,
        mbl=1.0e5, weight_water=weight_water, ea=1.0e12,
    )


# Item 4: lift-off boundary in closed form.
def test_item4_liftoff_boundary_closed_form():
    L, z = 200.0, 100.0
    w = 1000.0 * G / 1000.0
    a = (L**2 - z**2) / (2 * z)  # 150 m
    x_crit = a * acosh(1 + z / a)  # 164.792 m
    check = CatenaryAnalyzer(water_depth=z).check_touchdown(_line(L), 150.0)
    assert check["max_horizontal_reach"] == pytest.approx(x_crit, rel=1e-9)
    assert check["liftoff_horizontal_tension"] == pytest.approx(a * w, rel=1e-9)
    assert check["has_touchdown"] is True  # X = 150 m < 164.792 m


def test_item4_reach_beyond_liftoff_has_no_touchdown():
    check = CatenaryAnalyzer(water_depth=100.0).check_touchdown(_line(200.0), 170.0)
    assert check["has_touchdown"] is False


# Item 6: horizontal geometric tangent from the grounded reach equation.
def test_item6_geometric_tangent_matches_reach_derivative():
    z, L = 100.0, 500.0
    w = 1000.0 * G / 1000.0
    analyzer = CatenaryAnalyzer(water_depth=z)
    line = _line(L)
    res = analyzer.solve_catenary(line, horizontal_tension=100.0 * w)  # a = z = 100 m

    def reach(H):
        a = H / w
        return L - sqrt(z * (z + 2 * a)) + a * acosh(1 + z / a)

    H, dH = 100.0 * w, 1e-3
    dX = reach(H + dH) - reach(H - dH)
    k_fd = 2 * dH / dX  # about 60.460 kN/m
    stiff = analyzer.calculate_stiffness(line, res)
    assert stiff.geometric_stiffness == pytest.approx(k_fd, rel=1e-6)
    assert stiff.geometric_stiffness == pytest.approx(60.460, abs=1e-3)


# Item 61: T_top = H + w*z exactly, so a small positive H is admissible.
def test_item61_small_horizontal_tension_solved_directly():
    # w = 1 kN/m, z = 10 m, T = 10.05 kN gives H = 0.05 kN.
    analyzer = CatenaryAnalyzer(water_depth=10.0)
    line = _line(20.0, weight_water=1000.0 / G)
    res = analyzer.solve_for_horizontal_tension(line, target_fairlead_tension=10.05)
    assert res.horizontal_tension == pytest.approx(0.05, rel=1e-9)
    assert res.fairlead_tension == pytest.approx(10.05, rel=1e-9)


def test_item61_target_below_suspended_weight_rejected():
    analyzer = CatenaryAnalyzer(water_depth=10.0)
    line = _line(20.0, weight_water=1000.0 / G)
    with pytest.raises(ValueError, match="suspended weight"):
        analyzer.solve_for_horizontal_tension(line, target_fairlead_tension=9.0)


# Edge inputs: NaN, negative or zero spans and lengths, vertical and slack lines.
@pytest.mark.parametrize("H", [float("nan"), float("inf"), 0.0, -1.0])
def test_edge_nonfinite_or_vertical_horizontal_tension_rejected(H):
    # H = 0 is a vertical line; NaN must not pass the positivity check.
    with pytest.raises(ValueError, match="Horizontal tension"):
        CatenaryAnalyzer(water_depth=100.0).solve_catenary(_line(300.0), horizontal_tension=H)


@pytest.mark.parametrize("z", [float("nan"), 0.0, -5.0])
def test_edge_vertical_height_must_be_positive_finite(z):
    with pytest.raises(ValueError, match="Vertical height"):
        CatenaryAnalyzer(water_depth=100.0).solve_catenary(
            _line(300.0), horizontal_tension=100.0, vertical_height=z
        )


@pytest.mark.parametrize("length", [float("nan"), -1.0])
def test_edge_line_length_must_be_finite_nonnegative(length):
    with pytest.raises(ValueError, match="Line length"):
        CatenaryAnalyzer(water_depth=100.0).solve_catenary(_line(length), horizontal_tension=100.0)


def test_edge_nan_target_tension_rejected():
    with pytest.raises(ValueError, match="finite"):
        CatenaryAnalyzer(water_depth=100.0).solve_for_horizontal_tension(
            _line(300.0), target_fairlead_tension=float("nan")
        )


@pytest.mark.parametrize("length", [0.0, 50.0, 100.0])
def test_edge_line_not_longer_than_span_has_no_grounded_configuration(length):
    # A line no longer than the vertical span (or of unspecified zero length)
    # cannot lie on the seabed, so the touchdown boundary does not exist.
    with pytest.raises(ValueError, match="does not exceed the vertical span"):
        CatenaryAnalyzer(water_depth=100.0).check_touchdown(_line(length), 10.0)


def test_edge_slack_reach_touches_down():
    # Zero reach: the line hangs slack and lies on the seabed.
    check = CatenaryAnalyzer(water_depth=100.0).check_touchdown(_line(200.0), 0.0)
    assert check["has_touchdown"] is True


@pytest.mark.parametrize("X", [float("nan"), -1.0])
def test_edge_reach_must_be_finite_nonnegative(X):
    with pytest.raises(ValueError, match="Horizontal distance"):
        CatenaryAnalyzer(water_depth=100.0).check_touchdown(_line(200.0), X)


# Item 5: a grounded solution whose suspended arc exceeds the line is rejected.
def test_item5_suspended_arc_longer_than_line_rejected():
    # a = 150 m, z = 100 m: s = sqrt(100 * 400) = 200 m > L = 150 m.
    w = 1000.0 * G / 1000.0
    with pytest.raises(ValueError, match="exceeds the available line length"):
        CatenaryAnalyzer(water_depth=100.0).solve_catenary(
            _line(150.0), horizontal_tension=150.0 * w
        )


def test_item5_suspended_arc_equal_to_line_is_admissible():
    # s = 200 m = L: lift-off boundary, no grounded length.
    w = 1000.0 * G / 1000.0
    res = CatenaryAnalyzer(water_depth=100.0).solve_catenary(
        _line(200.0), horizontal_tension=150.0 * w
    )
    assert res.arc_length == pytest.approx(200.0, rel=1e-12)
    assert res.grounded_length == pytest.approx(0.0, abs=1e-9)
