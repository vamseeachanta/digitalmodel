# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Screening provenance contracts; no standard qualification is inferred."""

from dataclasses import replace
import json

import pytest

from digitalmodel.marine_ops.operation_envelope import (
    OPERATIONS,
    MotionLimit,
    operation_envelope,
)
from tests.marine_ops.test_envelope_validation import full_rao


@pytest.mark.parametrize("operation", list(OPERATIONS))
def test_catalogue_has_explicit_qualification_gaps(operation):
    """Issue #2769 requires unverified status pending standard evidence.

    Qualification is separate from calculation success. The synthetic period
    is a calculation input only; it supplies no planned operation duration.
    """
    result = operation_envelope(full_rao(), operation, tp_range_s=[12.0])
    data = json.loads(json.dumps(result.to_dict(), allow_nan=False))
    assert data["points"][0]["evaluated"] is True
    assert data["alpha_source"]["status"] == "unverified_screening"
    assert data["alpha_source"]["dependencies"] == {
        "planned_operation_period_h": None,
        "design_hs_m": None,
        "forecast_level": None,
    }
    qualification = data["citation_sidecar"]["qualification"]
    assert qualification == {
        "status": "NOT_EVALUATED",
        "reason": "Standard evidence and alpha selection inputs are unavailable.",
        "standard_designation": None,
        "standard_edition": None,
        "motion_limit_clause": None,
        "alpha_clause": None,
        "alpha_table": None,
        "evidence_reference": None,
    }


def test_catalogue_sidecar_records_exact_screening_inputs():
    """Literal inputs below are from envelope-basis.md, revision 2, table B6.

    B6 labels these values unverified; this tests transcription, not compliance.
    """
    result = operation_envelope(full_rao(), "transit", tp_range_s=[12.0])
    sidecar = result.to_dict()["citation_sidecar"]
    assert result.alpha_source["value"] == 0.90
    assert sidecar["catalogue_table"] == "B6"
    assert sidecar["motion_limits"] == [
        {"dof": "heave", "max_significant": 3.0, "unit": "m"},
        {"dof": "roll", "max_significant": 6.0, "unit": "deg"},
        {"dof": "pitch", "max_significant": 2.5, "unit": "deg"},
    ]


def test_custom_inputs_are_recorded_without_catalogue_attribution():
    """Synthetic alpha=0.75, C=2 m and unit gain give Hs=3 m by hand.

    From envelope-basis.md B1/B2: m0_wave=Hs²/16, s=2 sqrt(m0)=Hs/2,
    so alpha*C/(1/2) = 0.75*2/0.5 = 3. No standard value is supplied.
    A reused catalogue key and a caller's basis cannot establish qualification.
    """
    operation = replace(
        OPERATIONS["transit"],
        limits=(MotionLimit("heave", 2.0, "m"),),
        alpha=0.75,
        basis="caller claims qualification",
    )
    result = operation_envelope(full_rao(), operation, tp_range_s=[12.0])
    data = result.to_dict()
    assert result.hs_limit_at(12.0) == pytest.approx(3.0)
    assert data["alpha_source"]["value"] == 0.75
    assert data["alpha_source"]["basis"] == "caller claims qualification"
    assert data["alpha_source"]["status"] == "unverified_screening"
    assert data["citation_sidecar"]["catalogue_table"] is None
    assert data["citation_sidecar"]["motion_limits"] == [
        {"dof": "heave", "max_significant": 2.0, "unit": "m"},
    ]
    assert data["citation_sidecar"]["qualification"]["status"] == "NOT_EVALUATED"


def test_provenance_records_are_independent_between_results():
    """Mutating one returned gap record must not qualify another result."""
    first = operation_envelope(full_rao(), "transit", tp_range_s=[12.0])
    second = operation_envelope(full_rao(), "transit", tp_range_s=[12.0])
    first.citation_sidecar["qualification"]["status"] = "caller modified"
    first.citation_sidecar["motion_limits"].clear()
    first.alpha_source["dependencies"].clear()
    assert second.citation_sidecar["qualification"]["status"] == "NOT_EVALUATED"
    assert second.citation_sidecar["motion_limits"]
    assert second.alpha_source["dependencies"]["planned_operation_period_h"] is None


def _heave_band(frequencies, gains, headings=(0.0, 45.0, 90.0, 135.0, 180.0)):
    """Synthetic heave gains on every heading; every other DOF responds zero."""
    import numpy as np

    rao = full_rao()
    for name in ("surge", "sway", "heave", "roll", "pitch", "yaw"):
        component = getattr(rao, name)
        component.frequencies.values = np.array(frequencies, dtype=float)
        component.headings.values = np.array(headings, dtype=float)
        gain = np.array(gains, dtype=float) if name == "heave" else np.zeros(len(frequencies))
        component.magnitude = np.repeat(gain[:, None], len(headings), axis=1)
        component.phase = np.zeros_like(component.magnitude)
    return rao


def test_sidecar_denies_qualification_without_rao_conventions():
    """Issue #2768: RAOSet has no origin, heading-direction or phase field.

    The record states that gap. Relabelling every heading by +180 deg keeps the
    all-heading minimum (2.7 m: transit 0.9 x 3.0 / (2 x 0.5)) and moves only
    the reported heading, so a reported heading is in the supplied convention.
    """
    result = operation_envelope(full_rao(), "transit", tp_range_s=[12.0])
    data = json.loads(json.dumps(result.to_dict(), allow_nan=False))
    assert data["citation_sidecar"]["conventions"] == {
        "status": "NOT_EVALUATED",
        "reason": "RAOSet declares no reference origin or heading convention.",
        "analysis_tool": "OrcaWave", "source_file_declared": False,
        "reference_origin": None, "heading_convention": None,
        "phase_convention": None, "phase_used": False,
        "origin_dependent_dofs": ["heave"],
    }
    frequencies = [0.001, 0.1, 0.5, 1.0, 5.0, 15.0]
    base = _heave_band(frequencies, [1.0] * 6)
    base.heave.magnitude[:, 2] = 2.0
    turned = _heave_band(frequencies, [1.0] * 6, headings=(180.0, 225.0, 270.0, 315.0, 360.0))
    turned.heave.magnitude[:, 2] = 2.0
    first = operation_envelope(base, "transit", tp_range_s=[12.0]).points[0]
    second = operation_envelope(turned, "transit", tp_range_s=[12.0]).points[0]
    assert first.hs_limit_m == pytest.approx(2.7, rel=1e-3)
    assert second.hs_limit_m == pytest.approx(first.hs_limit_m, rel=1e-12)
    assert (first.governing_heading_deg, second.governing_heading_deg) == (90.0, 270.0)


def test_out_of_band_sensitivity_matches_explicit_zero_continuation():
    """Pierson-Moskowitz (gamma 1), Tp 12 s, unit heave gain on 0.3-2.0 rad/s.

    Basis B3: F(x) = exp(-1.25/x^4), wp = 2 pi/12 = 0.5236 rad/s. The held-edge
    share outside the band is f = (F(8) - F(2.0/wp) + F(0.3/wp)) / F(8)
    = (0.9996949 - 0.9941452 + 0.0000092) / 0.9996949 = 0.0055605.
    Zero response outside the band scales m0 by 1 - f, so the transit limit
    moves from 5.4 m to 5.4 / sqrt(1 - f) = 5.41508 m, ratio 1.0027919.
    """
    band = [0.3, 0.6, 1.0, 1.4, 1.7, 2.0]
    held = operation_envelope(_heave_band(band, [1.0] * 6), "transit",
                              tp_range_s=[12.0], gamma=1.0)
    zero = operation_envelope(
        _heave_band([0.001, 0.3 - 1e-9, *band, 2.0 + 1e-9, 15.0], [0.0, 0.0, *[1.0] * 6, 0.0, 0.0]),
        "transit", tp_range_s=[12.0], gamma=1.0)
    record = held.to_dict()["citation_sidecar"]["out_of_band"]
    h_held, h_zero = held.points[0].hs_limit_m, zero.points[0].hs_limit_m
    assert h_held == pytest.approx(5.4, rel=1e-6)
    assert record["max_extrapolated_energy_fraction"] == pytest.approx(0.0055605, rel=1e-3)
    assert record["zero_continuation_hs_ratio_max"] == pytest.approx(1.0027919, rel=1e-5)
    assert h_zero == pytest.approx(5.41508, rel=1e-4)
    assert h_held < h_zero <= h_held * record["zero_continuation_hs_ratio_max"] * (1 + 1e-4)
    assert (record["status"], record["continuation"]) == ("NOT_EVALUATED", "held_edge")
    assert record["unseen_resonance_bounded"] is False
    assert zero.citation_sidecar["out_of_band"]["max_extrapolated_energy_fraction"] == 0.0


@pytest.mark.parametrize("fraction", [float("nan"), None, False, True, -1., .010001, 1., 1e308])
def test_evidence_checks_each_evaluated_fraction(fraction):
    from digitalmodel.marine_ops.envelope_numerics import response_evidence

    rao, op = full_rao(), OPERATIONS["transit"]
    point = operation_envelope(rao, op, tp_range_s=[12.]).points[0]
    with pytest.raises((TypeError, ValueError), match="fraction"):
        response_evidence(rao, op, [point, replace(point, extrapolated_energy_fraction=fraction)])


def test_evidence_distinguishes_empty_points_from_coverage_gaps():
    from digitalmodel.marine_ops.envelope_numerics import response_evidence

    rao, op = full_rao(), OPERATIONS["transit"]
    point = operation_envelope(rao, op, tp_range_s=[12.]).points[0]
    gap = replace(point, status="insufficient_coverage", evaluated=False, hs_limit_m=None,
                  governing_heading_deg=None, extrapolated_energy_fraction=1.)
    edge = replace(point, extrapolated_energy_fraction=.01)
    assert response_evidence(rao, op, [gap])["out_of_band"]["zero_continuation_hs_ratio_max"] is None
    # B4 at the inclusive gate gives sqrt(100/99).
    record = response_evidence(rao, op, [gap, edge, point])["out_of_band"]
    assert record["zero_continuation_hs_ratio_max"] == pytest.approx(1.005037815259212)
    with pytest.raises(ValueError, match="points"):
        response_evidence(rao, op, [])
    with pytest.raises(ValueError, match="coverage"):
        response_evidence(rao, op, [replace(gap, extrapolated_energy_fraction=0.)])
