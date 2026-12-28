"""Hand-value and failing cases for comprehensive_analysis verdicts (#4966).

The other items of this part of the issue list are already covered by
``test_public_calculations_4966.py``, ``test_mooring_iteration_4952.py``,
``test_installation_tools_4963.py`` and ``test_no_invented_results_1630.py``.
This file adds what those tests leave open:

* ``PretensionAnalyzer.assess_convergence``: a line passes when
  |tension_diff_percent| <= tolerance x 100; the system converges only when
  every line passes; quality bands at 95 / 85 / 75 % of lines converged.
* ``StiffnessAnalyzer.analyze_characteristics``: eigen-decomposition of the
  translational block, k_i / k_j ratios and the anisotropy factor
  k_max / k_min of the diagonal terms.
* ``StiffnessAnalyzer.estimate_natural_periods``: refusals and non-periods.

No licensed solver is run; the inputs are small stand-in tables.
"""

import math
from types import SimpleNamespace

import numpy as np
import pandas as pd
import pytest

from digitalmodel.solvers.orcaflex.mooring_analysis.comprehensive_analysis.pretension import (
    PretensionAnalyzer,
)
from digitalmodel.solvers.orcaflex.mooring_analysis.comprehensive_analysis.stiffness import (
    StiffnessAnalyzer,
)


# ---------------------------------------------------------------------------
# assess_convergence
# ---------------------------------------------------------------------------

def pretension_table(diff_percent):
    names = [f"L{i + 1}" for i in range(len(diff_percent))]
    return SimpleNamespace(raw_dataframe=pd.DataFrame({
        "ObjectName": names,
        "tension_diff_percent": diff_percent,
        "target_tension": [100.0] * len(diff_percent),
        "current_tension": [100.0 + diff for diff in diff_percent],
    }))


def test_convergence_hand_case_one_line_outside_tolerance():
    # Tolerance 5 %: |1|, |-4|, |5| <= 5 pass; |6| > 5 fails (L4).
    # Lines converged 3 / 4 = 75 % -> band ">= 75" is "acceptable".
    # mean_convergence = 1 - (1 + 4 + 5 + 6) / 4 / 100 = 1 - 0.04 = 0.96.
    analyzer = PretensionAnalyzer(tolerance=0.05)
    metrics = analyzer.calculate_metrics(pretension_table([1.0, -4.0, 5.0, 6.0]))
    assert metrics.convergence_percentage == pytest.approx(75.0)
    assert metrics.mean_convergence == pytest.approx(0.96)
    assert metrics.max_deviation == pytest.approx(0.06)
    assert metrics.problem_lines == ["L4"]

    status = analyzer.assess_convergence(metrics)
    assert status.overall_converged is False  # one line outside 5 % must fail
    assert status.convergence_quality == "acceptable"
    assert status.critical_lines == ["L4"]


def test_convergence_every_line_within_tolerance_converges():
    # |-5.0| <= 5 at the limit and |2.5| <= 5: 2 / 2 = 100 % -> "excellent".
    analyzer = PretensionAnalyzer(tolerance=0.05)
    status = analyzer.assess_convergence(analyzer.calculate_metrics(pretension_table([-5.0, 2.5])))
    assert status.overall_converged is True
    assert status.convergence_quality == "excellent"
    assert status.critical_lines == []


@pytest.mark.parametrize(
    "converged, total, quality",
    [
        (19, 20, "excellent"),   # 95 %
        (18, 20, "good"),        # 90 %
        (17, 20, "good"),        # 85 %
        (16, 20, "acceptable"),  # 80 %
        (14, 20, "poor"),        # 70 %
    ],
)
def test_convergence_quality_bands(converged, total, quality):
    diffs = [0.0] * converged + [10.0] * (total - converged)
    analyzer = PretensionAnalyzer(tolerance=0.05)
    status = analyzer.assess_convergence(analyzer.calculate_metrics(pretension_table(diffs)))
    assert status.convergence_quality == quality
    # Even at 95 % one unconverged line keeps the system unconverged.
    assert status.overall_converged is False


def test_convergence_refuses_an_unknown_current_tension():
    analyzer = PretensionAnalyzer(tolerance=0.05)
    with pytest.raises(ValueError, match="current_tension"):
        data = pretension_table([1.0, 0.0])
        data.raw_dataframe.loc[1, "current_tension"] = np.nan
        analyzer.calculate_metrics(data)


def test_convergence_uses_measurement_over_reported_difference():
    data = pretension_table([0.0])
    data.raw_dataframe.loc[0, "current_tension"] = 120.0
    metrics = PretensionAnalyzer().calculate_metrics(data)
    assert metrics.max_deviation == pytest.approx(0.2)
    assert metrics.problem_lines == ["L1"]


def test_convergence_unknown_difference_is_refused():
    # A NaN difference is refused, not read as unconverged without a message (#8226).
    analyzer = PretensionAnalyzer(tolerance=0.05)
    with pytest.raises(ValueError, match="tension_diff_percent must be finite"):
        analyzer.calculate_metrics(pretension_table([1.0, float("nan")]))


# ---------------------------------------------------------------------------
# analyze_characteristics
# ---------------------------------------------------------------------------

def test_stiffness_characteristics_hand_case_coupled():
    # K = [[300, 100, 0], [100, 300, 0], [0, 0, 50]] kN/m.
    # xy block eigenvalues 300 +/- 100 = 400 and 200; z: 50.
    # Dominant direction (1, 1, 0) / sqrt 2; condition number 400 / 50 = 8.
    # Ratios: x/y = 300/300 = 1, x/z = y/z = 300/50 = 6; anisotropy 300/50 = 6.
    matrix = np.array([[300.0, 100.0, 0.0], [100.0, 300.0, 0.0], [0.0, 0.0, 50.0]])
    metrics = StiffnessAnalyzer().analyze_characteristics(matrix)
    assert sorted(metrics.stiffness_matrix.eigenvalues.real) == pytest.approx([50.0, 200.0, 400.0])
    direction = np.abs(metrics.dominant_direction)
    assert direction == pytest.approx([1 / math.sqrt(2), 1 / math.sqrt(2), 0.0])
    assert metrics.stiffness_matrix.condition_number == pytest.approx(8.0)
    assert metrics.stiffness_ratios == pytest.approx({"x/y": 1.0, "x/z": 6.0, "y/z": 6.0})
    assert metrics.anisotropy_factor == pytest.approx(6.0)
    assert metrics.system_characteristics == {
        "total_stiffness_x": 300.0, "total_stiffness_y": 300.0, "total_stiffness_z": 50.0,
    }


@pytest.mark.parametrize(
    "diagonal", [(100.0, 200.0, 400.0), (200.0, 400.0, 100.0), (400.0, 200.0, 100.0)]
)
def test_anisotropy_does_not_depend_on_axis_order(diagonal):
    # k_max / k_min = 400 / 100 = 4 whichever axis carries which stiffness.
    # Before the fix the ratio-of-ratios gave 2.0, 8.0 and 2.0 here.
    metrics = StiffnessAnalyzer().analyze_characteristics(np.diag(diagonal))
    assert metrics.anisotropy_factor == pytest.approx(4.0)


def test_unrestrained_direction_is_not_isotropic():
    # No sway or heave stiffness: the system is unbounded in anisotropy, not
    # isotropic. Before the fix (100, 0, 0) kN/m reported 1.0.
    analyzer = StiffnessAnalyzer()
    assert analyzer.analyze_characteristics(np.diag([100.0, 0.0, 0.0])).anisotropy_factor == math.inf
    assert analyzer.analyze_characteristics(np.diag([100.0, 50.0, 0.0])).anisotropy_factor == math.inf
    assert math.isnan(analyzer.analyze_characteristics(np.zeros((3, 3))).anisotropy_factor)
    assert math.isnan(
        analyzer.analyze_characteristics(np.diag([100.0, float("nan"), 50.0])).anisotropy_factor
    )


# ---------------------------------------------------------------------------
# estimate_natural_periods: cases that must fail
# ---------------------------------------------------------------------------

def test_natural_periods_heave_hand_case_and_non_periods():
    # Heave: m = 10 000 t, ma = 5 000 t, k = 1 500 kN/m.
    # T = 2 pi sqrt(1.5e7 kg / 1.5e6 N/m) = 2 pi sqrt(10 s^2) = 19.869 s.
    # Surge k = 0: no restoring force, T = inf. Sway k < 0: unstable, NaN.
    periods = StiffnessAnalyzer().estimate_natural_periods(
        np.diag([0.0, -10.0, 1500.0]), 10000.0, added_mass=(0.0, 0.0, 5000.0)
    )
    assert periods["heave"] == pytest.approx(19.869, abs=1e-3)
    assert periods["surge"] == math.inf
    assert math.isnan(periods["sway"])


@pytest.mark.parametrize(
    "mass, added_mass, match",
    [
        (0.0, (1.0, 1.0, 1.0), "mass"),
        (10000.0, (1.0, -1.0, 1.0), "added_mass"),
        (10000.0, (1.0, 1.0), "surge, sway and heave"),
    ],
)
def test_natural_periods_bad_mass_is_refused(mass, added_mass, match):
    with pytest.raises(ValueError, match=match):
        StiffnessAnalyzer().estimate_natural_periods(np.eye(3) * 100.0, mass, added_mass)
