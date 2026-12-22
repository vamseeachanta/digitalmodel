# ABOUTME: Issue #2331 — generic FFS decisions keep RSF/MAWP keys for RSF/MAWP
# ABOUTME: only, and the report footer names the method actually applied.
"""Explicit margin, rating and methodology semantics (issue #2331)."""

from __future__ import annotations

import pytest

from digitalmodel.asset_integrity.assessment.ffs_decision import (
    FFSDecision,
    decide,
    reduced_mawp,
    scaled_limit,
)
from digitalmodel.asset_integrity.assessment.ffs_report import API_579_FOOTER, FFSReport
from digitalmodel.units import Q_

RSFA = 0.90


def test_axial_stress_derating_is_not_a_mawp():
    """A stress limit shares the pressure dimension but is not a pressure rating."""
    limit = scaled_limit(Q_(240.0, "MPa"), "[pressure]", label="sigma_axial_limit")
    payload = decide(0.72, RSFA, 5.0, "pipeline", derate=limit).to_dict()
    assert payload["verdict"] == "DERATE"
    assert payload["rerated_mawp_psi"] is None
    assert payload["derated"] == pytest.approx(240.0 * 0.72 / RSFA)
    assert payload["derated_units"] == "MPa"
    assert payload["derated_rating"] == "limit"


def test_pressure_rerate_keeps_its_contract():
    payload = decide(0.72, RSFA, 5.0, "pressure",
                     derate=reduced_mawp(Q_(1000.0, "psi"))).to_dict()
    assert payload["rerated_mawp_psi"] == pytest.approx(800.0)
    assert payload["derated_rating"] == "mawp"
    assert (payload["rsf"], payload["rsf_a"], payload["margin_label"]) == (0.72, RSFA, "RSF")


@pytest.mark.parametrize("asset_class,label", [
    ("mooring_chain", "RF"), ("hull_plating", "t_ratio"), ("jacket_member", "RSR"),
])
def test_non_rsf_margin_is_not_reported_as_rsf(asset_class, label):
    payload = decide(0.95, RSFA, 5.0, asset_class).to_dict()
    assert payload["margin_label"] == label
    assert (payload["margin"], payload["margin_allowable"]) == (0.95, RSFA)
    assert payload["rsf"] is None and payload["rsf_a"] is None
    assert payload["rerated_mawp_psi"] is None and payload["derated_rating"] is None


def test_mooring_tension_derating_labelled_as_limit():
    limit = scaled_limit(Q_(8000.0, "kN"), "[force]", label="T_limit")
    payload = decide(0.72, RSFA, 5.0, "mooring_chain", derate=limit).to_dict()
    assert payload["rsf"] is None
    assert payload["derated_units"] == "kN" and payload["derated_rating"] == "limit"


def test_legacy_pressure_wrapper_unchanged():
    out = FFSDecision.decide(
        level1_verdict="REJECT", level2_verdict="REJECT",
        rsf=0.80, rsf_a=RSFA, t_mm_in=0.350, t_min_in=0.300,
        corrosion_rate_in_per_yr=0.005, design_pressure_psi=1000.0,
    )
    assert out["rsf"] == 0.80 and out["rsf_a"] == RSFA
    assert out["rerated_mawp_psi"] == pytest.approx(1000.0 * 0.80 / RSFA)


def test_footer_default_states_api_579():
    assert FFSReport._html_foot().count(API_579_FOOTER) == 1


def test_footer_names_a_method_outside_api_579_part_5():
    method = "ASME B31G (2012) modified B31G and DNV-RP-F101 (January 2015) criteria are applied."
    footer = FFSReport._html_foot(methodology=method)
    assert method in footer
    assert "API 579-1" not in footer


@pytest.mark.parametrize("bad", ["", "   ", None])
def test_footer_rejects_missing_methodology(bad):
    with pytest.raises(ValueError, match="methodology"):
        FFSReport._html_foot(methodology=bad)


def test_footer_escapes_methodology():
    assert "&lt;b&gt;" in FFSReport._html_foot(methodology="<b>bounded membrane screen</b>")
