"""Value tests for public OrcaFlex calculations and verdicts (#4966).

Every expected value is worked by hand from the formula the function states,
with small stand-in objects; no licensed solver is run. Verdicts come first,
then loads and capacities, then the wave helpers.

Hand formulas used here:

* Pretension: pass when |T - T_target| / T_target x 100 <= tolerance (%).
* Fender resultant: pass when | |sum F_i| - R | / R x 100 <= tolerance (%).
* Line length update: dL_i = L_i / EA_i x (T - T_target), the new arc length
  arc + sum dL_i is clamped to L_calc (1 -/+ tolerance / 100) and the free
  section takes the difference.
* Single-DOF period: T = 2 pi sqrt((m + ma) / k), SI units.
* Undamped receptance: |[K - omega^2 M]^-1_jj|; unbounded where singular.
* Wave helpers, as the code states them: Tz / Tp = 0.6673 + 0.05037 g
  - 0.00623 g^2 + 0.0003341 g^3; Hmax = Hs sqrt(ln(10800 / Tz) / 2), capped
  at 1.86 Hs; T_assoc = 1.05 Tz; g = exp(5.75 - 1.15 Tp / sqrt(Hs)) between
  Tp / sqrt(Hs) = 3.6 (g = 5) and 5 (g = 1).
"""

import math
from runpy import run_module
from unittest.mock import MagicMock, patch
import sys

import numpy as np
import pandas as pd
import pytest

from digitalmodel.solvers.orcaflex.modular_input_validation.level_2_orcaflex import (
    Level2OrcaFlexValidator,
)
from digitalmodel.solvers.orcaflex.modular_input_validation.models import ValidationStatus
from digitalmodel.solvers.orcaflex.mooring_analysis.natural_periods import (
    NaturalPeriodAnalyzer,
    NaturalPeriods,
    VesselMassProperties,
    calculate_natural_periods_from_stiffness,
)

MOORING_MODULE = "digitalmodel.solvers.orcaflex.mooring"
NAN = float("nan")
INF = float("inf")


@pytest.fixture(scope="module")
def mooring():
    dependencies = (
        "assetutilities.common.file_management",
        "assetutilities.common.utilities",
        "digitalmodel.solvers.orcaflex.all_vars",
        "digitalmodel.solvers.orcaflex.orcaflex_preprocess",
        "digitalmodel.solvers.orcaflex.orcaflex_utilities",
        "digitalmodel.solvers.orcaflex.visualization",
    )
    with patch.dict(sys.modules, {name: MagicMock() for name in dependencies}):
        sys.modules.pop(MOORING_MODULE, None)
        return run_module(MOORING_MODULE)["Mooring"]()


@pytest.fixture(scope="module")
def utilities():
    from digitalmodel.solvers.orcaflex.orcaflex_utilities import OrcaflexUtilities

    return OrcaflexUtilities()


# ---------------------------------------------------------------------------
# Verdicts: mooring pretension
# ---------------------------------------------------------------------------

PRETENSION = {"target_pretension": {"tolerance": 5.0}}


def tensions(current, target=(1000.0,)):
    if len(target) == 1:
        target = target * len(current)
    return pd.DataFrame(
        {
            "ObjectName": [f"Line{i + 1}" for i in range(len(current))],
            "current_tension": list(current),
            "target_tension": list(target),
        }
    )


@pytest.mark.parametrize(
    "current, expected",
    [
        ((1000.0, 1000.0), True),  # 0 %
        ((1050.0, 950.0), True),  # 5 % each side: on the limit passes
        ((1049.9, 1000.0), True),  # 4.99 %
        ((1050.1, 1000.0), False),  # 5.01 %
        ((1000.0, 900.0), False),  # one line 10 % slack fails the set
    ],
)
def test_pretension_criterion_hand_cases(mooring, current, expected):
    assert mooring.get_tension_criteria({}, PRETENSION, tensions(current)) is expected


@pytest.mark.parametrize("bad", [NAN, INF, None, "n/a"])
def test_pretension_missing_or_nonfinite_tension_is_refused(mooring, bad):
    # Before #4966 a NaN tension gave NaN > tolerance == False: a pass.
    with pytest.raises(ValueError):
        mooring.get_tension_criteria({}, PRETENSION, tensions((1000.0, bad)))


@pytest.mark.parametrize("bad", [0.0, -1000.0, NAN, INF])
def test_pretension_zero_or_nonfinite_target_is_refused(mooring, bad):
    with pytest.raises(ValueError):
        mooring.get_tension_criteria({}, PRETENSION, tensions((1000.0,), (bad,)))


@pytest.mark.parametrize("bad", [NAN, INF, -1.0, None])
def test_pretension_bad_tolerance_is_refused(mooring, bad):
    with pytest.raises(ValueError):
        mooring.get_tension_criteria(
            {}, {"target_pretension": {"tolerance": bad}}, tensions((1000.0,))
        )


def test_pretension_with_no_lines_is_not_a_pass(mooring):
    with pytest.raises(ValueError):
        mooring.get_tension_criteria({}, PRETENSION, tensions(()))


# ---------------------------------------------------------------------------
# Verdicts: fender resultant
# ---------------------------------------------------------------------------

FENDER = {"target_fender_force": {"tolerance": 5.0, "resultant_force": 500.0}}


def fenders(forces):
    return {"fender_force_df": pd.DataFrame({"current_fender_force": list(forces)})}


@pytest.mark.parametrize(
    "forces, expected",
    [
        ((-300.0, -200.0), True),  # |-500| = 500: 0 %
        ((-300.0, -175.0), True),  # 475: 5 %, on the limit
        ((-300.0, -174.0), False),  # 474: 5.2 %
        ((-300.0, -230.0), False),  # 530: 6 %
    ],
)
def test_fender_criterion_hand_cases(mooring, forces, expected):
    assert mooring.get_fender_criteria({}, FENDER, fenders(forces)) is expected


@pytest.mark.parametrize("bad", [NAN, INF, None])
def test_fender_missing_force_is_refused(mooring, bad):
    # Before #4966 pandas .sum() skipped a NaN force: (-500, NaN) passed.
    with pytest.raises(ValueError):
        mooring.get_fender_criteria({}, FENDER, fenders((-500.0, bad)))


@pytest.mark.parametrize("bad", [0.0, -500.0, NAN])
def test_fender_zero_or_nonfinite_target_is_refused(mooring, bad):
    group = {"target_fender_force": {"tolerance": 5.0, "resultant_force": bad}}
    with pytest.raises(ValueError):
        mooring.get_fender_criteria({}, group, fenders((-500.0,)))


def test_fender_nonfinite_tolerance_is_refused(mooring):
    group = {"target_fender_force": {"tolerance": NAN, "resultant_force": 500.0}}
    with pytest.raises(ValueError):
        mooring.get_fender_criteria({}, group, fenders((-500.0,)))


def test_no_fenders_is_not_a_pass(mooring):
    # Before #4966 an empty table summed to 0 against target 500: 100 % off,
    # a fail; it is now refused outright as there is nothing to check.
    with pytest.raises(ValueError):
        mooring.get_fender_criteria({}, FENDER, fenders(()))


# ---------------------------------------------------------------------------
# Verdicts: Level 2 validator, with a stand-in for the solver load
# ---------------------------------------------------------------------------


@pytest.fixture
def model_file(tmp_path):
    path = tmp_path / "model.yml"
    path.write_text("General: {}\n")
    return path


def level2(monkeypatch, model_data, available=True, loaded=True):
    validator = Level2OrcaFlexValidator()
    validator.orcaflex_available = available
    validator.orcaflex_version = "stand-in"
    monkeypatch.setattr(
        validator,
        "_load_with_orcaflex",
        lambda path: (loaded, model_data, None if loaded else "load failed"),
    )
    return validator


GOOD_MODEL = {
    "stage": "Static State",
    "mode": "Time Domain",
    "warnings": [],
    "object_count": 3,
    "statics_converged": True,
    "statics_errors": [],
}


def test_level2_converged_model_passes(monkeypatch, model_file):
    result = level2(monkeypatch, dict(GOOD_MODEL)).validate(model_file)
    assert result.status is ValidationStatus.PASS
    assert result.static_analysis_passed is True


def test_level2_warning_is_not_a_plain_pass(monkeypatch, model_file):
    data = dict(GOOD_MODEL, warnings=["line clashes"])
    assert level2(monkeypatch, data).validate(model_file).status is ValidationStatus.WARN


@pytest.mark.parametrize(
    "data",
    [
        dict(GOOD_MODEL, statics_converged=False),
        {k: v for k, v in GOOD_MODEL.items() if k != "statics_converged"},
        dict(GOOD_MODEL, object_count=0),
        {k: v for k, v in GOOD_MODEL.items() if k != "object_count"},
        None,
        {},
    ],
    ids=["not-converged", "convergence-missing", "no-objects", "count-missing",
         "no-model-data", "empty-model-data"],
)
def test_level2_missing_or_failed_statics_fails(monkeypatch, model_file, data):
    result = level2(monkeypatch, data).validate(model_file)
    assert result.status is ValidationStatus.FAIL
    assert result.static_analysis_passed is False


def test_level2_load_failure_fails(monkeypatch, model_file):
    result = level2(monkeypatch, None, loaded=False).validate(model_file)
    assert result.status is ValidationStatus.FAIL


def test_level2_without_solver_is_skipped_not_passed(monkeypatch, model_file):
    result = level2(monkeypatch, dict(GOOD_MODEL), available=False).validate(model_file)
    assert result.status is ValidationStatus.SKIPPED


def test_level2_missing_file_fails(monkeypatch, tmp_path):
    result = level2(monkeypatch, dict(GOOD_MODEL)).validate(tmp_path / "absent.yml")
    assert result.status is ValidationStatus.FAIL


# ---------------------------------------------------------------------------
# Verdicts: natural periods against the stated typical ranges
# ---------------------------------------------------------------------------


def test_validate_ranges_hand_case_fpso():
    # FPSO ranges in the code: surge, sway 100-300 s; heave 8-20 s;
    # roll 10-30 s; pitch 8-20 s; yaw 50-150 s.
    periods = NaturalPeriods(surge=150.0, sway=50.0, heave=8.0, roll=30.0,
                             pitch=20.1, yaw=150.0)
    assert periods.validate_ranges("FPSO") == {
        "surge": True, "sway": False, "heave": True,
        "roll": True, "pitch": False, "yaw": True,
    }


def test_validate_ranges_nan_and_infinite_periods_do_not_pass():
    periods = NaturalPeriods(surge=NAN, sway=INF, heave=NAN, roll=INF,
                             pitch=NAN, yaw=-INF)
    for vessel in ("FPSO", "LNGC", "FSO"):
        assert not any(periods.validate_ranges(vessel).values())


def test_validate_ranges_lngc_bounds():
    # LNGC heave 6-15 s: 15 is inside, 15.01 outside.
    inside = NaturalPeriods(100, 100, 15.0, 10, 10, 50)
    outside = NaturalPeriods(100, 100, 15.01, 10, 10, 50)
    assert inside.validate_ranges("LNGC")["heave"] is True
    assert outside.validate_ranges("LNGC")["heave"] is False


# ---------------------------------------------------------------------------
# Loads: line length update for the next pretension iteration
# ---------------------------------------------------------------------------


def line_row(tolerance=10.0):
    return {
        "ObjectName": "Line1",
        "line_EA": [1.0e5, 2.0e5],  # kN
        "target_tension": 1000.0,  # kN
        "calculated_length": 300.0,  # m
        "tolerance": tolerance,  # %
        "section_to_be_modified": 1,
    }


@pytest.mark.parametrize(
    "tension, expected_section, clamped",
    [
        # Too tight, 1100 kN: dL = 100/1e5 x 100 + 200/2e5 x 100 = 0.2 m
        # paid out; arc 300.2 m, section 2 = 300.2 - 100 = 200.2 m.
        (1100.0, 200.2, False),
        # Too slack, 900 kN: 0.2 m hauled in; section 2 = 199.8 m.
        (900.0, 199.8, False),
        # On target: no change.
        (1000.0, 200.0, False),
    ],
)
def test_line_length_update_hand_cases(mooring, tension, expected_section, clamped):
    lengths, reached = mooring.evaluate_line_length_next_iteration(
        line_row(), tension, 300.0, [100.0, 200.0]
    )
    assert lengths[0] == pytest.approx(100.0)
    assert lengths[1] == pytest.approx(expected_section, abs=1e-4)
    assert reached is clamped


def test_line_length_update_is_clamped_to_the_length_tolerance(mooring):
    # 2000 kN: dL = 1 + 1 = 2 m, arc 302 m; 0.5 % of 300 m caps it at
    # 301.5 m, so section 2 = 301.5 - 100 = 201.5 m.
    lengths, reached = mooring.evaluate_line_length_next_iteration(
        line_row(tolerance=0.5), 2000.0, 300.0, [100.0, 200.0]
    )
    assert lengths[1] == pytest.approx(201.5, abs=1e-4)
    assert reached is True


# ---------------------------------------------------------------------------
# Capacities and responses: natural periods and receptance
# ---------------------------------------------------------------------------

VESSEL = VesselMassProperties(
    mass=1000.0, inertia_xx=1.0e5, inertia_yy=1.0e6, inertia_zz=1.0e6,
    added_mass_factor=1.5,
)
K_DIAG_KN = [100.0, 200.0, 1.0e4, 1.0e5, 1.0e6, 1.0e4]  # kN/m, kN m/rad

# 2 pi sqrt(1.5 m / k), m in kg (kg m^2), k in N/m (N m/rad):
HAND_PERIODS = {
    "surge": 24.3347,  # 2 pi sqrt(1.5e6 / 1e5) = 2 pi sqrt(15)
    "sway": 17.2072,  # 2 pi sqrt(7.5)
    "heave": 2.43347,  # 2 pi sqrt(0.15)
    "roll": 7.69530,  # 2 pi sqrt(1.5e8 / 1e8)
    "pitch": 7.69530,  # 2 pi sqrt(1.5e9 / 1e9)
    "yaw": 76.9530,  # 2 pi sqrt(1.5e9 / 1e7)
}


@pytest.mark.parametrize("coupled", [False, True])
def test_natural_periods_from_stiffness_hand_case(coupled):
    periods = calculate_natural_periods_from_stiffness(
        np.diag(K_DIAG_KN), VESSEL, units="kN", include_coupling=coupled
    ).to_dict()
    for dof, expected in HAND_PERIODS.items():
        assert periods[dof] == pytest.approx(expected, rel=1e-5), dof


def test_natural_periods_si_units_are_a_thousand_times_softer():
    si = calculate_natural_periods_from_stiffness(
        np.diag(K_DIAG_KN), VESSEL, units="SI", include_coupling=False
    )
    # k / 1000 lengthens T by sqrt(1000).
    assert si.surge == pytest.approx(HAND_PERIODS["surge"] * math.sqrt(1000), rel=1e-5)


def test_zero_and_negative_stiffness_are_not_finite_periods():
    k = list(K_DIAG_KN)
    k[0], k[5] = 0.0, -100.0
    periods = calculate_natural_periods_from_stiffness(
        np.diag(k), VESSEL, units="kN", include_coupling=False
    )
    assert periods.surge == INF
    assert math.isnan(periods.yaw)
    assert periods.unstable_eigenvalues


def test_natural_periods_need_stated_added_mass():
    with pytest.raises(TypeError):
        calculate_natural_periods_from_stiffness(np.diag(K_DIAG_KN), {"mass": 1000.0})
    no_added = VesselMassProperties(mass=1000.0, inertia_xx=1e5, inertia_yy=1e6,
                                    inertia_zz=1e6)
    with pytest.raises(ValueError):
        calculate_natural_periods_from_stiffness(np.diag(K_DIAG_KN), no_added)


def receptance_analyzer(k_si):
    analyzer = NaturalPeriodAnalyzer()
    analyzer.set_vessel_properties(
        VesselMassProperties(mass=1.0, inertia_xx=1.0, inertia_yy=1.0,
                             inertia_zz=1.0, added_mass_factor=1.0)
    )
    analyzer.set_stiffness_matrix(np.diag(k_si), units="SI")
    return analyzer


def test_frequency_response_hand_case():
    # m = 1 t = 1000 kg (or kg m^2), k = 1e5 N/m on every DOF.
    # f = 0: 1/k = 1e-5 m/N. f = 1 Hz: 1/|1e5 - (2 pi)^2 x 1000| = 1.65230e-5.
    freqs, response = receptance_analyzer([1.0e5] * 6).calculate_frequency_response(
        (0.0, 1.0), num_points=2
    )
    assert freqs.tolist() == [0.0, 1.0]
    for dof in response:
        assert response[dof][0] == pytest.approx(1.0e-5, rel=1e-12)
        assert response[dof][1] == pytest.approx(1.65230e-5, rel=1e-5)


def test_frequency_response_above_resonance_hand_case():
    # f = 2 Hz: omega^2 m = (4 pi)^2 x 1000 = 157 913.67 > k: 1/57 913.67.
    _, response = receptance_analyzer([1.0e5] * 6).calculate_frequency_response(
        (2.0, 2.0), num_points=1
    )
    assert response["surge"][0] == pytest.approx(1.0 / 57913.67, rel=1e-6)


def test_frequency_response_singular_is_unbounded_not_an_invented_value():
    # Zero yaw stiffness at f = 0 makes K - omega^2 M singular. The undamped
    # response there is unbounded; before #4966 every DOF was given 1e6.
    k = [1.0e5] * 5 + [0.0]
    _, response = receptance_analyzer(k).calculate_frequency_response(
        (0.0, 0.0), num_points=1
    )
    assert response["yaw"][0] == INF


def test_frequency_response_needs_both_matrices():
    with pytest.raises(ValueError):
        NaturalPeriodAnalyzer().calculate_frequency_response()


# ---------------------------------------------------------------------------
# Wave helpers used to build the operating-window load cases
# ---------------------------------------------------------------------------


@pytest.mark.parametrize(
    "tp, peakedness, expected",
    [
        # 10 x (0.6673 + 0.05037 - 0.00623 + 0.0003341) = 7.1177 -> 7.12
        (10.0, 1.0, 7.12),
        # 10 x (0.6673 + 0.166221 - 0.0678447 + 0.0120066) = 7.7768 -> 7.78
        (10.0, 3.3, 7.78),
        # 16 x 0.7117741 = 11.388 -> 11.39
        (16.0, 1.0, 11.39),
    ],
)
def test_theoretical_tz_hand_cases(utilities, tp, peakedness, expected):
    assert utilities.get_theoretical_tz({"tp": tp, "peakedness": peakedness}) == expected


def test_theoretical_hmax_below_the_cap(utilities):
    # Tz = 11.39 s, N = 10800 / 11.39 = 948.2, sqrt(ln N / 2) = 1.85129 < 1.86:
    # Hmax = 4 x 1.85129 = 7.405 -> 7.41 m.
    assert utilities.get_theoretical_hmax({"hs": 4.0, "tp": 16.0, "peakedness": 1.0}) == 7.41


def test_theoretical_hmax_never_exceeds_its_stated_cap(utilities):
    # Tz = 7.12 s: sqrt(ln(10800 / 7.12) / 2) = 1.913 is above 1.86 Hs.
    hmax = utilities.get_theoretical_hmax({"hs": 4.0, "tp": 10.0, "peakedness": 1.0})
    assert hmax <= round(1.86 * 4.0, 2)


def test_theoretical_hmax_nonfinite_height_is_refused(utilities):
    with pytest.raises(ValueError, match="hs"):
        utilities.get_theoretical_hmax(dict(hs=NAN, tp=16.0, peakedness=1.0))


def test_theoretical_hmax_nonfinite_period_is_not_a_number(utilities):
    assert math.isnan(utilities.get_theoretical_hmax(dict(hs=4.0, tp=NAN, peakedness=1.0)))


def test_theoretical_hmax_zero_period_is_refused(utilities):
    with pytest.raises(ZeroDivisionError):
        utilities.get_theoretical_hmax({"hs": 4.0, "tp": 0.0, "peakedness": 1.0})


def test_theoretical_associated_period(utilities):
    # 1.05 x Tz(10 s, 1) = 1.05 x 7.12 = 7.476 -> 7.48
    assert utilities.get_theoretical_tassociated({"tp": 10.0, "peakedness": 1.0}) == 7.48


@pytest.mark.parametrize(
    "hs, tp, expected",
    [
        (4.0, 6.0, 5),  # Tp / sqrt(Hs) = 3.0 <= 3.6
        (4.0, 8.0, 3.16),  # 4.0: exp(5.75 - 4.6) = exp(1.15) = 3.158
        (4.0, 12.0, 1),  # 6.0 >= 5
    ],
)
def test_theoretical_peak_enhancement_hand_cases(utilities, hs, tp, expected):
    value = utilities.get_theoretical_wave_peak_enhancement_factor({"hs": hs, "tp": tp})
    assert value == expected


def test_theoretical_peak_enhancement_nonfinite_is_not_a_number(utilities):
    value = utilities.get_theoretical_wave_peak_enhancement_factor({"hs": 4.0, "tp": NAN})
    assert math.isnan(value)


@pytest.mark.parametrize("tp, expected", [(9.9, 2), (10.0, 8)])
def test_regional_peak_enhancement_as_tabulated(utilities, tp, expected):
    value = utilities.get_wave_peak_enhancement_factor_by_region({"region": "Gayana", "tp": tp})
    assert value == expected


def test_unknown_region_has_no_peak_enhancement_factor(utilities):
    # Before #4966 an unknown region returned 0, which is not a JONSWAP
    # factor (gamma >= 1) and went on into Tz and Hmax.
    with pytest.raises(ValueError, match="region"):
        utilities.get_wave_peak_enhancement_factor_by_region({"region": "North Sea", "tp": 10.0})


@pytest.mark.parametrize("tp", [NAN, 0.0, -5.0])
def test_regional_peak_enhancement_bad_period_is_refused(utilities, tp):
    # Before #4966 a NaN period fell through to the Tp >= 10 s value, 8.
    with pytest.raises(ValueError):
        utilities.get_wave_peak_enhancement_factor_by_region({"region": "Gayana", "tp": tp})
