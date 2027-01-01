# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Envelope alpha from the DNV-OS-H101 selector (#6760 item 1).

Alpha values are those of DNV-OS-H101, October 2011, Sec.4 Tables 4-1 to 4-3,
already pinned by tests/marine_ops/test_envelope_alpha_factor.py. Hs limits are
by hand from envelope-basis.md B1/B2: for unit gain, Hs_limit = 2 alpha C.
"""

from dataclasses import replace
import json

import pytest

from digitalmodel.marine_ops.operation_envelope import (
    OPERATIONS,
    MotionLimit,
    envelope_for_operations,
    operation_envelope,
)
from tests.marine_ops.test_envelope_validation import full_rao

HEAVE_ONLY = replace(OPERATIONS["transit"], limits=(MotionLimit("heave", 2.0, "m"),),
                     alpha=0.75, basis="synthetic heave-only operation")


def test_selected_alpha_sets_the_limit_by_hand():
    """T_POP 24 h, Hs 4 m, level C: Table 4-1 gives 0.76; 2 x 0.76 x 2.0 = 3.04 m."""
    result = operation_envelope(full_rao(), HEAVE_ONLY, tp_range_s=[12.0],
                                planned_operation_period_h=24, design_hs_m=4.0)
    assert result.alpha == pytest.approx(0.76, rel=0, abs=1e-12)
    assert result.hs_limit_at(12.0) == pytest.approx(3.04, rel=1e-9)


def test_selected_alpha_scales_a_catalogue_envelope():
    """Level A, 12 h, 6 m: Table 4-3 gives 0.88 against the catalogue 0.90."""
    base = operation_envelope(full_rao(), "transit", tp_range_s=[8.0, 12.0])
    chosen = operation_envelope(full_rao(), "transit", tp_range_s=[8.0, 12.0],
                                planned_operation_period_h=12, design_hs_m=6.0,
                                forecast_level="A")
    for tp in (8.0, 12.0):
        assert chosen.hs_limit_at(tp) == pytest.approx(base.hs_limit_at(tp) * 0.88 / 0.90,
                                                       rel=1e-9)


def test_selection_record_reaches_alpha_source_and_qualification():
    result = operation_envelope(full_rao(), "heavy_lift", tp_range_s=[12.0],
                                planned_operation_period_h=36, design_hs_m=4.0,
                                forecast_level="B")
    data = json.loads(json.dumps(result.to_dict(), allow_nan=False))
    source = data["alpha_source"]
    assert source["status"] == "tabulated"
    assert source["value"] == pytest.approx(0.77, rel=0, abs=1e-12)  # Table 4-2
    assert source["catalogue_value"] == 0.85
    assert source["table_reference"] == "Table 4-2"
    assert source["dependencies"] == {"planned_operation_period_h": 36.0,
                                      "design_hs_m": 4.0, "forecast_level": "B",
                                      "monitoring": False}
    assert source["current_edition_status"] == "DNV-ST-N001 not checked; assumed"
    assert data["alpha"] == source["value"]
    qualification = data["citation_sidecar"]["qualification"]
    assert qualification == {
        "status": "NOT_EVALUATED",
        "reason": "Motion limits (table B6) have no standard clause or project basis.",
        "standard_designation": "DNV-OS-H101",
        "standard_edition": "October 2011",
        "motion_limit_clause": None,
        "alpha_clause": "Sec.4 B702, B705, B707, B708",
        "alpha_table": "Table 4-2",
        "evidence_reference":
            "https://rules.dnv.com/docs/pdf/dnvpm/codes/docs/2011-10/Os-H101.pdf",
    }
    assert data["citation_sidecar"]["catalogue_table"] == "B6"
    assert data["citation_sidecar"]["limits_status"] == "unverified_screening"


def test_forecast_level_defaults_to_table_4_1():
    result = operation_envelope(full_rao(), "transit", tp_range_s=[12.0],
                                planned_operation_period_h=12, design_hs_m=1.0)
    assert result.alpha_source["table_reference"] == "Table 4-1"
    assert result.alpha == pytest.approx(0.65, rel=0, abs=1e-12)
    assert result.alpha_source["dependencies"]["forecast_level"] == "C"


def test_no_inputs_keep_the_catalogue_alpha():
    result = operation_envelope(full_rao(), "transit", tp_range_s=[12.0])
    assert result.alpha == 0.90
    assert result.alpha_source["status"] == "unverified_screening"
    assert result.citation_sidecar["qualification"]["alpha_table"] is None


@pytest.mark.parametrize("kwargs", [
    {"planned_operation_period_h": 24},
    {"design_hs_m": 2.0},
    {"forecast_level": "A"},
    {"design_hs_m": 2.0, "forecast_level": "B"},
])
def test_partial_selection_inputs_are_refused(kwargs):
    with pytest.raises(ValueError, match="needs"):
        operation_envelope(full_rao(), "transit", tp_range_s=[12.0], **kwargs)


@pytest.mark.parametrize("kwargs, match", [
    ({"planned_operation_period_h": 84, "design_hs_m": 2.0}, "planned_operation_period_h"),
    ({"planned_operation_period_h": 24, "design_hs_m": 0.5}, "design_hs_m"),
    ({"planned_operation_period_h": True, "design_hs_m": 2.0}, "planned_operation_period_h"),
    ({"planned_operation_period_h": 24, "design_hs_m": 2.0, "forecast_level": "D"},
     "forecast_level"),
])
def test_selector_refusals_propagate(kwargs, match):
    with pytest.raises((TypeError, ValueError), match=match):
        operation_envelope(full_rao(), "transit", tp_range_s=[12.0], **kwargs)


def test_envelope_for_operations_passes_the_selection_to_every_operation():
    results = envelope_for_operations(full_rao(), ["transit", "heavy_lift"],
                                      tp_range_s=[12.0], planned_operation_period_h=48,
                                      design_hs_m=2.0)
    for result in results.values():
        assert result.alpha == pytest.approx(0.68, rel=0, abs=1e-12)  # Table 4-1
        assert result.alpha_source["table_reference"] == "Table 4-1"


def test_selection_records_are_independent_between_results():
    kwargs = dict(tp_range_s=[12.0], planned_operation_period_h=24, design_hs_m=2.0)
    first = operation_envelope(full_rao(), "transit", **kwargs)
    second = operation_envelope(full_rao(), "transit", **kwargs)
    first.alpha_source["dependencies"].clear()
    first.citation_sidecar["qualification"]["alpha_table"] = "caller modified"
    assert second.alpha_source["dependencies"]["design_hs_m"] == 2.0
    assert second.citation_sidecar["qualification"]["alpha_table"] == "Table 4-1"
