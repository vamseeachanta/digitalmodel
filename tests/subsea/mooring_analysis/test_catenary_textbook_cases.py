"""Hand-value regressions for grounded catenary geometry and stiffness.

Textbook relations for a uniform, inextensible line rising a vertical span h
from a horizontal seabed tangent, with catenary parameter a = H/w
(General Physics I: Classical Mechanics, section 19.3, The Catenary, 2024 web
edition, https://phys.libretexts.org/@go/page/92208):

    reach              x = a * acosh(1 + h/a)
    suspended length   s = sqrt(h^2 + 2*a*h)
    horizontal tension H = w * a
    top tension        T = w * (a + h)

The hand values below were evaluated from these relations with mpmath at
50 significant digits, independently of the code under test. All line data
are synthetic: weight_water = 100 kg/m with the analyzer's g = 9.81 m/s^2
gives w = 0.981 kN/m.

The defect this guards against: evaluating the reach as a*(cosh(h/a) - 1),
which swaps the horizontal and vertical coordinates and gives 5.004 m
instead of 443.568 m for a = 1000 m, h = 100 m.
"""

import json
from dataclasses import replace
from math import acosh, atan, degrees, inf, isfinite, nextafter, sqrt

import pytest
from click.testing import CliRunner

from digitalmodel.subsea.mooring_analysis.catenary import CatenaryAnalyzer, LiftOffError
from digitalmodel.subsea.mooring_analysis.cli import cli
from digitalmodel.subsea.mooring_analysis.models import (
    MOORING_MATERIALS, LineType, MooringLineProperties,
)

W = 0.981  # kN/m, from 100 kg/m * 9.81 m/s^2 / 1000
REL = 1e-9


def _line(length: float = 5000.0) -> MooringLineProperties:
    return MooringLineProperties(
        line_type=LineType.CHAIN, length=length, diameter=84.0,
        mbl=10000.0, weight_water=100.0, ea=850000.0,
    )


# (a m, h m, reach x m, suspended s m, H kN, T kN, geometric stiffness kN/m)
CASES = [
    # acosh(1.1) = ln(1.1 + sqrt(0.21)) = 0.4435682544; s = sqrt(210000)
    (1000.0, 100.0, 443.568254385, 458.257569496, 981.0, 1079.1, 137.539935224),
    # acosh(2) = ln(2 + sqrt(3)) = 1.3169578969; s = 100*sqrt(3)
    (100.0, 100.0, 131.695789692, 173.205080757, 98.1, 196.2, 6.04595075868),
    # acosh(1.125) = ln(1.125 + sqrt(0.265625)) = 0.4949329231; s = sqrt(42500)
    (400.0, 50.0, 197.973169238, 206.155281281, 392.4, 441.45, 99.4760217486),
    # acosh(1.75) = ln(1.75 + sqrt(2.0625)) = 1.1588103604; s = sqrt(8.25e6)
    (2000.0, 1500.0, 2317.62072086, 2872.28132327, 1962.0, 3433.5, 8.57934265366),
]
IDS = ["a1000_h100", "a100_h100", "a400_h50", "a2000_h1500"]


@pytest.mark.parametrize("a, h, reach, suspended, H, T, _k", CASES, ids=IDS)
def test_solve_catenary_matches_textbook_hand_values(a, h, reach, suspended, H, T, _k):
    result = CatenaryAnalyzer(water_depth=h).solve_catenary(_line(), horizontal_tension=W * a)

    assert result.catenary_parameter == pytest.approx(a, rel=REL)
    assert result.horizontal_distance == pytest.approx(reach, rel=REL)
    assert result.arc_length == pytest.approx(suspended, rel=REL)
    assert result.horizontal_tension == pytest.approx(H, rel=REL)
    assert result.touchdown_tension == pytest.approx(H, rel=REL)
    assert result.fairlead_tension == pytest.approx(T, rel=REL)
    # tan(theta) = V/H = w*s/(w*a) = s/a at the top of the suspended span.
    assert result.fairlead_angle == pytest.approx(degrees(atan(suspended / a)), rel=REL)
    assert result.grounded_length == pytest.approx(5000.0 - suspended, rel=REL)


def test_reach_is_not_the_swapped_coordinate_value():
    """a = 1000 m, h = 100 m: 443.568 m, not a*(cosh(h/a) - 1) = 5.004 m."""
    result = CatenaryAnalyzer(water_depth=100.0).solve_catenary(_line(), horizontal_tension=981.0)
    assert result.horizontal_distance == pytest.approx(443.568254385, rel=REL)
    assert result.horizontal_distance > 400.0


@pytest.mark.parametrize("a, h, reach, suspended, H, T", [c[:6] for c in CASES], ids=IDS)
def test_inverse_solve_recovers_horizontal_tension(a, h, reach, suspended, H, T):
    """T = w*(a + h) inverts to H = T - w*h."""
    result = CatenaryAnalyzer(water_depth=h).solve_for_horizontal_tension(
        _line(), target_fairlead_tension=T, tolerance=1e-6,
    )
    assert result.horizontal_tension == pytest.approx(H, rel=1e-6)
    assert result.horizontal_distance == pytest.approx(reach, rel=1e-6)


def _grounded_reach(H: float, h: float, length: float) -> float:
    """Anchor-to-fairlead reach X = L - s + x of a grounded line (math only)."""
    a = H / W
    return length - sqrt(h * h + 2 * a * h) + a * acosh(1 + h / a)


@pytest.mark.parametrize("a, h, reach, suspended, H, T, k_geom", CASES, ids=IDS)
def test_geometric_stiffness_matches_hand_value_and_finite_difference(
    a, h, reach, suspended, H, T, k_geom,
):
    """k_geom = dH/dX = w / [acosh(1 + h/a) - 2h/s] at fixed h and L."""
    line = _line()
    analyzer = CatenaryAnalyzer(water_depth=h)
    stiffness = analyzer.calculate_stiffness(line, analyzer.solve_catenary(line, H))

    assert stiffness.geometric_stiffness == pytest.approx(k_geom, rel=1e-9)
    # Independent oracle: central difference of the reach with respect to H.
    dH = 1e-4 * H
    dX = _grounded_reach(H + dH, h, line.length) - _grounded_reach(H - dH, h, line.length)
    assert stiffness.geometric_stiffness == pytest.approx(2 * dH / dX, rel=1e-5)
    assert stiffness.elastic_stiffness == pytest.approx(850000.0 / line.length, rel=REL)
    # Series combination with the frictionless elastic term EA/L.
    expected_h = 1 / (1 / k_geom + line.length / 850000.0)
    assert stiffness.horizontal_stiffness == pytest.approx(expected_h, rel=1e-9)


@pytest.mark.parametrize(
    "a, h, expected",
    [
        # r = h/a = 1e-4 and 1e-3: series branch; 1.001e-3: closed form.
        (1.0e6, 100.0, 4162217.80550405),
        (1.0e5, 100.0, 131674.188099875),
        (99900.0, 100.0, 131476.785401314),
    ],
)
def test_geometric_stiffness_small_rise_ratio_is_stable(a, h, expected):
    """Hand values from mpmath at 60 digits; the closed form cancels near r = 0."""
    line = _line(length=1.0e6)
    analyzer = CatenaryAnalyzer(water_depth=h)
    stiffness = analyzer.calculate_stiffness(line, analyzer.solve_catenary(line, W * a))
    assert stiffness.geometric_stiffness == pytest.approx(expected, rel=1e-9)


@pytest.mark.parametrize(
    "length, a_liftoff, reach_max, H_liftoff",
    [
        # L = sqrt(210000) m: a = (L^2 - h^2)/(2h) = 1000 m, the 1000/100 case.
        (sqrt(210000.0), 1000.0, 443.568254385, 981.0),
        # L = 2000 m: a = (4e6 - 1e4)/200 = 19950 m.
        (2000.0, 19950.0, 1996.66499821, 19570.95),
    ],
)
def test_check_touchdown_liftoff_boundary(length, a_liftoff, reach_max, H_liftoff):
    """At lift-off s = L, so a = (L^2 - h^2)/(2h) and x = a*acosh(1 + h/a)."""
    analyzer = CatenaryAnalyzer(water_depth=100.0)
    inside = analyzer.check_touchdown(_line(length), horizontal_distance=0.99 * reach_max)
    outside = analyzer.check_touchdown(_line(length), horizontal_distance=1.01 * reach_max)

    assert inside['max_horizontal_reach'] == pytest.approx(reach_max, rel=REL)
    assert inside['liftoff_horizontal_tension'] == pytest.approx(H_liftoff, rel=REL)
    assert inside['min_horizontal_tension'] == inside['liftoff_horizontal_tension']
    assert inside['has_touchdown'] is True
    assert inside['margin'] == pytest.approx(0.01 * reach_max, rel=1e-6)
    assert outside['has_touchdown'] is False
    assert outside['margin'] is None


def test_check_touchdown_rejects_line_not_longer_than_span():
    with pytest.raises(ValueError, match="does not exceed the vertical span"):
        CatenaryAnalyzer(water_depth=100.0).check_touchdown(_line(100.0), 50.0)


def test_cli_catenary_reports_textbook_values(tmp_path):
    """mooring-analysis catenary on the a = 1000 m, h = 100 m case."""
    out = tmp_path / "catenary.json"
    result = CliRunner().invoke(cli, [
        "catenary", "--water-depth", "100", "--line-length", "2000",
        "--line-weight", "100", "--horizontal-tension", "981", "-o", str(out),
    ])

    assert result.exit_code == 0, result.output
    assert "Horizontal Distance:   443.57 m" in result.output
    assert "Arc Length:            458.26 m" in result.output
    assert "Fairlead Tension:      1079.10 kN" in result.output
    data = json.loads(out.read_text())["catenary"]
    assert data == {
        "horizontal_tension": 981.0,
        "fairlead_tension": 1079.1,
        "touchdown_tension": 981.0,
        "arc_length": 458.26,
        "horizontal_distance": 443.57,
        "fairlead_angle": 24.62,
        "grounded_length": 1541.74,
    }
    stiffness = json.loads(out.read_text())["stiffness"]
    assert stiffness["geometric"] == pytest.approx(137.54, abs=0.005)
    assert stiffness["vertical"] == pytest.approx(8.90, abs=0.005)


def test_cli_catenary_target_fairlead_tension():
    """T = 1079.1 kN at h = 100 m inverts to H = 1079.1 - 0.981*100 = 981 kN."""
    result = CliRunner().invoke(cli, [
        "catenary", "--water-depth", "100", "--line-length", "2000",
        "--line-weight", "100", "--fairlead-tension", "1079.1",
    ])
    assert result.exit_code == 0, result.output
    assert "Horizontal Tension:    981.00 kN" in result.output
    assert "Horizontal Distance:   443.57 m" in result.output


@pytest.mark.parametrize(
    "a, h, expected",
    [
        (1000.0, 100.0, 8.904309978496795),
        (100.0, 100.0, 3.148078147710102),
        (400.0, 50.0, 7.992877724538574),
        (2000.0, 1500.0, 3.535211987171930),
    ],
    ids=IDS,
)
def test_vertical_stiffness_matches_hand_value_and_fixed_reach_difference(a, h, expected):
    """dV/dz at fixed X and L; hand values evaluated with Decimal at 60 digits.

    X=L-s+a*acosh(1+z/a), V=w*s. Implicit differentiation gives
    da/dz=z/(s*D), D=acosh(1+z/a)-2z/s, hence
    dV/dz=w*(z+a)/s+(w/D)*(z/s)**2.
    """
    line = _line()
    analyzer = CatenaryAnalyzer(water_depth=h)
    result = analyzer.solve_catenary(line, W * a)
    stiffness = analyzer.calculate_stiffness(line, result)
    assert stiffness.vertical_stiffness == pytest.approx(expected, rel=REL)

    # Independent oracle: solve the reach constraint at each perturbed height,
    # then difference the vertical force. No stiffness formula enters the solve.
    target_reach = _grounded_reach(W * a, h, line.length)

    def vertical_force(height):
        low, high = 0.5 * a, 2.0 * a
        for _ in range(80):
            trial = (low + high) / 2
            if _grounded_reach(W * trial, height, line.length) < target_reach:
                low = trial
            else:
                high = trial
        trial = (low + high) / 2
        assert _grounded_reach(W * trial, height, line.length) == pytest.approx(
            target_reach, abs=1e-9,
        )
        suspended = sqrt(height * (height + 2 * trial))
        assert suspended < line.length
        return W * suspended

    dz = 1e-4 * h
    numerical = (vertical_force(h + dz) - vertical_force(h - dz)) / (2 * dz)
    assert stiffness.vertical_stiffness == pytest.approx(numerical, rel=1e-6)


def test_stiffness_rejects_arc_longer_than_line():
    """Grounded derivatives require enough total length for the suspended arc."""
    analyzer = CatenaryAnalyzer(water_depth=100.0)
    line = _line(length=300.0)
    # s = 458.258 m, so the solution itself is refused for this line.
    with pytest.raises(LiftOffError, match="458.258 m exceeds the available line length"):
        analyzer.solve_catenary(line, horizontal_tension=981.0)
    # The derivative refuses a solution that belongs to a longer line.
    result = analyzer.solve_catenary(_line(length=500.0), horizontal_tension=981.0)
    with pytest.raises(ValueError, match="suspended arc exceeds line length"):
        analyzer.calculate_stiffness(line, result)


def test_stiffness_accepts_liftoff_boundary():
    """The grounded derivative remains defined on the s=L boundary."""
    analyzer = CatenaryAnalyzer(water_depth=100.0)
    line = _line(length=sqrt(210000.0))
    result = analyzer.solve_catenary(line, horizontal_tension=981.0)
    stiffness = analyzer.calculate_stiffness(line, result)
    assert stiffness.vertical_stiffness == pytest.approx(8.904309978496795, rel=REL)


@pytest.mark.parametrize(
    "length, weight, tension_args",
    [
        # s = 458.258 m > L = 300 m.
        ("300", "100", ["--horizontal-tension", "981"]),
        # w = 1.42245 kN/m, L = 500 m: lift-off at a = (L^2 - h^2)/(2h) = 1200 m,
        # T = w*(a + h) = 1849.185 kN. T = 2000 kN needs s = 520.773 m > L.
        ("500", "145", ["--fairlead-tension", "2000"]),
    ],
    ids=["horizontal_tension", "fairlead_tension"],
)
def test_cli_rejects_grounded_stiffness_beyond_liftoff(tmp_path, length, weight, tension_args):
    out = tmp_path / "invalid.json"
    result = CliRunner().invoke(cli, [
        "catenary", "--water-depth", "100", "--line-length", length,
        "--line-weight", weight, *tension_args, "-o", str(out),
    ])
    assert result.exit_code != 0
    assert "the line lifts off" in result.output
    assert not out.exists()


def test_touchdown_rejects_negative_horizontal_distance():
    with pytest.raises(ValueError, match="non-negative"):
        CatenaryAnalyzer(water_depth=100.0).check_touchdown(_line(), -1.0)


@pytest.mark.parametrize(
    "depth, length_factor, weight",
    [
        (100.0, 20.0, 100.0),
        (731.2, 1.5, 145.0),
        (731.2, 20.3, 145.0),
        (0.7, 1.01, 27.5),
    ],
)
def test_stiffness_accepts_touchdown_tension_round_trip(depth, length_factor, weight):
    """A reported lift-off tension remains usable through both public methods."""
    line = replace(_line(depth * length_factor), weight_water=weight)
    analyzer = CatenaryAnalyzer(water_depth=depth)
    limit = analyzer.check_touchdown(line, horizontal_distance=0.0)
    result = analyzer.solve_catenary(line, limit["liftoff_horizontal_tension"])

    assert result.arc_length == pytest.approx(line.length, rel=2e-15)
    stiffness = analyzer.calculate_stiffness(line, result)
    assert isfinite(stiffness.geometric_stiffness)
    assert stiffness.geometric_stiffness > 0.0
    assert isfinite(stiffness.vertical_stiffness)
    assert stiffness.vertical_stiffness > 0.0


def test_stiffness_accepts_one_ulp_liftoff_roundoff():
    """One representable length above lift-off is numerical roundoff."""
    line = _line(length=2000.0)
    analyzer = CatenaryAnalyzer(water_depth=100.0)
    limit = analyzer.check_touchdown(line, horizontal_distance=0.0)
    result = analyzer.solve_catenary(line, limit["liftoff_horizontal_tension"])
    rounded = replace(result, arc_length=nextafter(line.length, inf))
    reference = analyzer.calculate_stiffness(line, replace(result, arc_length=line.length))

    stiffness = analyzer.calculate_stiffness(line, rounded)
    assert stiffness.geometric_stiffness == reference.geometric_stiffness
    assert stiffness.vertical_stiffness == pytest.approx(reference.vertical_stiffness, rel=REL)


def test_stiffness_rejects_liftoff_excess_beyond_roundoff():
    """A relative tension excess of 1e-8 exceeds the rounding allowance."""
    line = _line(length=2000.0)
    analyzer = CatenaryAnalyzer(water_depth=100.0)
    limit = analyzer.check_touchdown(line, horizontal_distance=0.0)
    tension = limit["liftoff_horizontal_tension"] * (1 + 1e-8)
    with pytest.raises(LiftOffError):
        analyzer.solve_catenary(line, tension)

    result = analyzer.solve_catenary(_line(length=2001.0), tension)
    assert result.arc_length > line.length
    with pytest.raises(ValueError, match="suspended arc exceeds line length"):
        analyzer.calculate_stiffness(line, result)


@pytest.mark.parametrize("material_name", [
    "chain_r3_84", "chain_r3_102", "chain_r4_84", "wire_76",
])
def test_stiffness_identifies_unset_library_line_length(material_name):
    """Material templates require an application length before stiffness analysis."""
    line = replace(MOORING_MATERIALS[material_name], length=0.0)
    analyzer = CatenaryAnalyzer(water_depth=100.0)
    result = analyzer.solve_catenary(line, horizontal_tension=981.0)

    with pytest.raises(ValueError, match="Line length is not set.*positive"):
        analyzer.calculate_stiffness(line, result)


def test_stiffness_rejects_negative_total_line_length():
    line = _line(length=-1.0)
    analyzer = CatenaryAnalyzer(water_depth=100.0)
    with pytest.raises(ValueError, match="Line length must be"):
        analyzer.solve_catenary(line, horizontal_tension=981.0)

    result = analyzer.solve_catenary(_line(length=500.0), horizontal_tension=981.0)
    with pytest.raises(ValueError, match="positive total line length"):
        analyzer.calculate_stiffness(line, result)


def test_check_touchdown_reach_keeps_precision_for_tiny_span():
    """#4349: L 2000 m, z 0.001 m, so a = (L^2 - z^2)/(2z) = 1.9999999995e9 m.

    x = a*acosh(1 + z/a) = a*asinh(L/a); mpmath at 50 digits gives
    1999.99999999966667 m for both forms, about L - L^3/(6a^2), never above L.
    In double precision 1 + z/a = 1 + 5e-13 rounds, and the acosh form returns
    2000.0889 m; the asinh form keeps full precision.
    """
    import numpy as np

    length, depth = 2000.0, 0.001
    a = (length**2 - depth**2) / (2 * depth)
    reference = 1999.99999999966667
    old_form = a * np.arccosh(1 + depth / a)
    assert old_form - reference > 0.08  # precision loss of the acosh form
    limit = CatenaryAnalyzer(water_depth=depth).check_touchdown(
        _line(length), horizontal_distance=0.0
    )
    assert limit["max_horizontal_reach"] == pytest.approx(reference, rel=1e-14)
    assert limit["max_horizontal_reach"] < length


def test_cli_rejects_two_tension_definitions():
    # At w = 0.981 kN/m and z = 100 m, H = 1500 requires T = 1598.1 kN.
    result = CliRunner().invoke(cli, [
        "catenary", "--water-depth", "100", "--line-length", "600",
        "--line-weight", "100", "--horizontal-tension", "1500",
        "--fairlead-tension", "1079.1",
    ])
    assert result.exit_code != 0
    assert "--horizontal-tension" in result.output and "--fairlead-tension" in result.output
