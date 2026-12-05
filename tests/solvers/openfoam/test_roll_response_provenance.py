# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Coefficient provenance flags and condition retuning for coupled roll (#1578).

All inputs are synthetic. The flags are caller attestations about how the
coefficients were produced; the response function performs neither
interpolation nor extrapolation and cannot verify the declaration.

Hand impedances (Z = C + K - I*omega**2 + i*omega*(B + B_tank), Theta = F/Z):
condition A: I=2, C=10, B=2, K=1, B_tank=0.5, omega=2, F=1
    Z0 = 2+4i, Zc = 3+5i;
condition B: I=3, C=20, B=1, K=2, B_tank=1, omega=2, F=1
    Z0 = 8+2i, Zc = 10+4i.
"""

from dataclasses import replace

import pytest

from digitalmodel.solvers.openfoam.sloshing_coupling_analysis import (
    coupled_roll_response,
)
from digitalmodel.solvers.openfoam.sloshing_coupling_models import (
    NormalizedRollCoefficients,
)


def _coefficients(**overrides):
    values = dict(
        stiffness=1.0,
        damping=0.5,
        omega_rad_s=2.0,
        reference_amplitude_rad=0.2,
        frequency_support_rad_s=(1.0, 3.0),
        amplitude_support_rad=(0.0, 1.0),
        condition="synthetic tank A at fixed fill",
        normalization="per_roll_angle_and_rate",
        stiffness_unit="N.m/rad",
        damping_unit="N.m/(rad/s)",
    )
    values.update(overrides)
    return NormalizedRollCoefficients(**values)


def _solve(coefficients, **overrides):
    inputs = dict(inertia_kg_m2=2.0, restoring_nm_per_rad=10.0,
                  damping_nm_s_per_rad=2.0, omega_rad_s=2.0,
                  excitation_moment_nm=1.0, coefficients=coefficients)
    inputs.update(overrides)
    return coupled_roll_response(**inputs)


def _amplitudes(result):
    return (result.baseline_amplitude_rad, result.coupled_amplitude_rad,
            result.reduction_percent)


# --- flags ---------------------------------------------------------------------

def test_unspecified_flags_default_to_unknown_not_false():
    coefficients = _coefficients()
    assert coefficients.interpolated is None
    assert coefficients.extrapolated is None
    result = _solve(coefficients)
    assert result.coefficient_interpolated is None
    assert result.coefficient_extrapolated is None
    assert result.coefficient_provenance == "unknown"


def test_direct_evaluation_is_distinct_from_unknown():
    result = _solve(_coefficients(interpolated=False, extrapolated=False))
    assert result.coefficient_provenance == "direct"
    assert result.coefficient_interpolated is False
    assert result.coefficient_extrapolated is False


def test_interpolated_record_is_accepted_and_reported():
    result = _solve(_coefficients(interpolated=True, extrapolated=False))
    assert result.coefficient_provenance == "interpolated"
    assert result.coefficient_interpolated is True


@pytest.mark.parametrize("interpolated,extrapolated", [
    (True, None), (None, False), (False, None)])
def test_partly_declared_flags_stay_unknown(interpolated, extrapolated):
    result = _solve(_coefficients(interpolated=interpolated, extrapolated=extrapolated))
    assert result.coefficient_provenance == "unknown"


def test_flags_do_not_change_the_numbers():
    base = _amplitudes(_solve(_coefficients()))
    for flags in ({"interpolated": False, "extrapolated": False},
                  {"interpolated": True, "extrapolated": False}):
        assert _amplitudes(_solve(_coefficients(**flags))) == base


@pytest.mark.parametrize("flag", ["interpolated", "extrapolated"])
@pytest.mark.parametrize("value", [0, 1, "yes", "False", 1.0, [True]])
def test_non_boolean_flags_are_rejected(flag, value):
    with pytest.raises(ValueError, match=f"{flag}.*boolean"):
        _solve(_coefficients(**{flag: value}))


@pytest.mark.parametrize("interpolated", [None, False, True])
def test_declared_extrapolation_is_refused_even_inside_support(interpolated):
    # omega=2 lies inside the declared (1, 3) support; the declaration alone refuses.
    with pytest.raises(ValueError, match="extrapolat"):
        _solve(_coefficients(interpolated=interpolated, extrapolated=True))


def test_support_checks_still_apply_to_flagged_records():
    coefficients = _coefficients(interpolated=False, extrapolated=False,
                                 frequency_support_rad_s=(2.5, 3.0))
    with pytest.raises(ValueError, match="frequency.*support"):
        _solve(coefficients)


# --- retuning ----------------------------------------------------------------------

def test_two_conditions_are_each_recalculated_and_keep_their_provenance():
    a = _coefficients(condition="synthetic tank A at fixed fill",
                      interpolated=False, extrapolated=False)
    b = _coefficients(stiffness=2.0, damping=1.0, condition="synthetic tank B retuned",
                      interpolated=True, extrapolated=False)
    result_a = _solve(a)
    result_b = _solve(b, inertia_kg_m2=3.0, restoring_nm_per_rad=20.0,
                      damping_nm_s_per_rad=1.0)

    assert result_a.baseline_response_rad == pytest.approx(1 / complex(2, 4))
    assert result_a.coupled_response_rad == pytest.approx(1 / complex(3, 5))
    assert result_b.baseline_response_rad == pytest.approx(1 / complex(8, 2))
    assert result_b.coupled_response_rad == pytest.approx(1 / complex(10, 4))
    assert result_a.reduction_percent == pytest.approx(
        100 * (1 - abs(complex(2, 4)) / abs(complex(3, 5))))
    assert result_b.reduction_percent == pytest.approx(
        100 * (1 - abs(complex(8, 2)) / abs(complex(10, 4))))

    assert result_a.coefficients.condition == "synthetic tank A at fixed fill"
    assert result_b.coefficients.condition == "synthetic tank B retuned"
    assert result_a.coefficient_provenance == "direct"
    assert result_b.coefficient_provenance == "interpolated"
    assert result_b.coefficients.reference_amplitude_rad == 0.2


def test_unit_scaling_leaves_responses_and_flags_unchanged():
    scale = 1000.0
    flagged = _coefficients(interpolated=True, extrapolated=False)
    scaled = replace(flagged, stiffness=flagged.stiffness * scale,
                     damping=flagged.damping * scale)
    base = _solve(flagged)
    result = _solve(scaled, inertia_kg_m2=2.0 * scale, restoring_nm_per_rad=10.0 * scale,
                    damping_nm_s_per_rad=2.0 * scale, excitation_moment_nm=scale)
    assert result.coupled_response_rad == pytest.approx(base.coupled_response_rad)
    assert result.reduction_percent == pytest.approx(base.reduction_percent)
    assert result.coefficient_provenance == base.coefficient_provenance == "interpolated"
