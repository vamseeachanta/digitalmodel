"""Fail-closed regressions for issue #3279: dent, composite repair, RSF, pipeline skill.

Findings A28, A29, A30 (dent_assessment), A32, A33 (composite_repair),
A53, A55 (rsf_calculations) and A56 (pipeline_skill). Missing, non-finite or
non-applicable inputs shall raise or return an explicit not-evaluated status;
they shall not produce a favourable screening outcome.
"""

import math
from types import SimpleNamespace

import pytest

from digitalmodel.asset_integrity.composite_repair import (
    CompositeRepairParameters,
    RepairContext,
    recommend_composite_repair,
    recommend_from_ffs_result,
)
from digitalmodel.asset_integrity.dent_assessment import VERDICT_ORDER, assess_dent
from digitalmodel.asset_integrity.pipeline_skill import PipelineInput, pipeline_integrity
from digitalmodel.asset_integrity.rsf_calculations import check_ffs_level1, process_ut_grid

NAN = float("nan")
INF = float("inf")
FLAGS = dict(on_weld=False, restrained=False, with_gouge_or_metal_loss=False)


# --- A28: non-finite dent geometry / limits ---------------------------------------------------


@pytest.mark.parametrize(
    "args, kwargs",
    [
        ((12.0, 0.5, 0.2, NAN, 5.0), {}),
        ((12.0, 0.5, 0.2, 5.0, NAN), {}),
        ((12.0, 0.5, NAN, 5.0, 5.0), {}),
        ((INF, 0.5, 0.2, 5.0, 5.0), {}),
        ((12.0, NAN, 0.2, 5.0, 5.0), {}),
        ((12.0, 0.5, 0.2, INF, 5.0), {}),
        ((12.0, 0.5, 0.2, 5.0, 5.0), {"strain_limit": NAN}),
        ((12.0, 0.5, 0.2, 5.0, 5.0), {"strain_limit": 0.0}),
        ((12.0, 0.5, 0.2, 5.0, 5.0), {"plain_dent_depth_limit": NAN}),
        ((12.0, 0.5, 0.2, 5.0, 5.0), {"weld_dent_depth_limit": NAN}),
    ],
)
def test_a28_non_finite_dent_inputs_raise(args, kwargs):
    """A28: NaN strain inputs or limits must not disable the strain branch."""
    with pytest.raises(ValueError):
        assess_dent(*args, **FLAGS, **kwargs)


# --- A29: absent profile dimensions / unconfirmed feature flags -------------------------------


def test_a29_missing_dent_lengths_do_not_accept():
    """A29: depth-only screen without strain lengths is not a clearance."""
    r = assess_dent(12.0, 0.5, 0.2, **FLAGS)
    assert r.verdict == "NEEDS_ASSESSMENT"
    assert "strain" in r.governing_criterion.lower()


def test_a29_one_dent_length_missing_does_not_accept():
    """A29: one profile direction is insufficient for the strain screen."""
    r = assess_dent(12.0, 0.5, 0.2, 5.0, None, **FLAGS)
    assert r.verdict == "NEEDS_ASSESSMENT"


def test_a29_unconfirmed_feature_flags_do_not_accept():
    """A29: omitted weld/restraint/gouge flags are unknown, not False."""
    confirmed = assess_dent(12.0, 0.5, 0.2, 12.0, 12.0, **FLAGS)
    assert confirmed.verdict == "ACCEPT"
    r = assess_dent(12.0, 0.5, 0.2, 12.0, 12.0)
    assert r.verdict == "NEEDS_ASSESSMENT"
    assert "unconfirmed" in r.governing_criterion.lower()


def test_a29_non_boolean_feature_flag_raises():
    """A29: a truthy string is not a feature confirmation."""
    with pytest.raises(TypeError):
        assess_dent(12.0, 0.5, 0.2, 12.0, 12.0, on_weld="no", restrained=False,
                    with_gouge_or_metal_loss=False)


# --- A30: feature flags must not override a worse strain/depth outcome ------------------------


def test_a30_weld_flag_does_not_hide_strain_exceedance():
    """A30: a weld dent with 43 % strain cannot be MONITOR."""
    r = assess_dent(12.0, 0.5, 0.2, 1.0, 1.0, on_weld=True, restrained=False,
                    with_gouge_or_metal_loss=False)
    assert r.strain.eps_max > 0.06
    assert VERDICT_ORDER[r.verdict] >= VERDICT_ORDER["NEEDS_ASSESSMENT"]


def test_a30_gouge_flag_does_not_hide_weld_depth_rejection():
    """A30: gouge routing preserves the weld-depth REJECT."""
    r = assess_dent(24.0, 0.5, 0.05 * 24.0, 30.0, 30.0, on_weld=True,
                    restrained=False, with_gouge_or_metal_loss=True)
    assert r.verdict == "REJECT"


# --- A32: missing repair context --------------------------------------------------------------


FULL_CONTEXT = {
    "active_leak": False,
    "through_wall_now": False,
    "through_wall_within_repair_life": False,
    "service": "oil",
    "pressure_psi": 900.0,
    "repair_life_yr": 5.0,
    "axial_load": False,
}


@pytest.mark.parametrize("context", [None, {}, {"pressure_psi": 500.0}])
def test_a32_missing_repair_context_raises(context):
    """A32: absent leak/service/load/life confirmations are not a favourable case."""
    with pytest.raises(ValueError, match="missing"):
        recommend_composite_repair(context)


def test_a32_ffs_repair_without_context_raises():
    """A32: the FFS join cannot synthesize a non-leaking zero-pressure case."""
    with pytest.raises(ValueError, match="missing"):
        recommend_from_ffs_result(SimpleNamespace(verdict="REPAIR"), None)


def test_a32_direct_context_requires_confirmations():
    """A32: RepairContext has no favourable defaults for confirmations."""
    with pytest.raises(TypeError):
        RepairContext()


def test_a32_non_boolean_confirmation_raises():
    """A32: a truthy string is not a leak-state confirmation."""
    with pytest.raises(TypeError):
        recommend_composite_repair({**FULL_CONTEXT, "active_leak": "no"})


def test_a32_complete_context_still_screens():
    """A32: complete explicit context keeps the existing class screen."""
    rec = recommend_composite_repair(FULL_CONTEXT)
    assert rec.candidate_classes == ["C", "D"]
    assert rec.reinspection_interval_yr == 2.5


# --- A33: non-finite context / class limits ---------------------------------------------------


@pytest.mark.parametrize(
    "override",
    [
        {"pressure_psi": NAN},
        {"pressure_psi": INF},
        {"temperature_f": NAN},
        {"repair_life_yr": NAN},
        {"repair_life_yr": INF},
    ],
)
def test_a33_non_finite_context_raises(override):
    """A33: NaN pressure/temperature/life must not keep classes eligible."""
    with pytest.raises(ValueError):
        recommend_composite_repair({**FULL_CONTEXT, **override})


@pytest.mark.parametrize("value", [NAN, INF])
def test_a33_non_finite_class_limit_raises(value):
    """A33: class limits must be finite to screen against."""
    limits = {k: 2500.0 for k in "ABCDE"}
    limits["C"] = value
    with pytest.raises(ValueError):
        CompositeRepairParameters(max_pressure_psi_by_class=limits)


@pytest.mark.parametrize("name", ["default_temperature_f", "default_repair_life_yr",
                                  "reinspection_fraction_of_repair_life"])
def test_a33_non_finite_parameters_raise(name):
    """A33: NaN practice defaults are rejected."""
    with pytest.raises(ValueError):
        CompositeRepairParameters(**{name: NAN})


# --- A53: Level 1 acceptance ignores pressure capacity ----------------------------------------


@pytest.mark.parametrize(
    "smys, od, e",
    [(0.0, 12.0, 1.0), (NAN, 12.0, 1.0), (65000.0, NAN, 1.0), (65000.0, INF, 1.0),
     (65000.0, 12.0, 0.0), (65000.0, 12.0, NAN), (65000.0, 12.0, 1.5)],
)
def test_a53_invalid_material_or_factor_raises(smys, od, e):
    """A53: zero/NaN SMYS, diameter or weld efficiency is rejected."""
    with pytest.raises(ValueError):
        check_ffs_level1(0.5, 0.25, 0.5, 1000.0, smys, od, weld_efficiency=e,
                         design_factor=0.72)


@pytest.mark.parametrize("t", [NAN, INF])
def test_a53_non_finite_thickness_raises(t):
    """A53: non-finite wall thickness is rejected."""
    with pytest.raises(ValueError):
        check_ffs_level1(t, 0.25, 0.5, 1000.0, 65000.0, 12.0, design_factor=0.72)


def test_a53_pressure_capacity_failure_is_not_acceptable():
    """A53: MAWP below design pressure cannot be acceptable."""
    r = check_ffs_level1(0.5, 0.25, 0.5, 1000.0, 10000.0, 12.0, design_factor=0.72)
    assert r["mawp_psi"] < 1000.0
    assert r["mawp_reduced"] is True
    assert r["acceptable"] is False


# --- A55: blank / NaN UT readings -------------------------------------------------------------


def _csv(tmp_path, text):
    path = tmp_path / "grid.csv"
    path.write_text(text)
    return path


@pytest.mark.parametrize(
    "text",
    ["NaN,,\n", "0.4,0.4\n0.4,\n", "0.4,inf\n", "0.4,0.4\n0.4\n", ",,\n"],
)
def test_a55_incomplete_or_non_finite_grid_raises(tmp_path, text):
    """A55: missing or non-finite readings cannot yield zero critical points."""
    with pytest.raises(ValueError):
        process_ut_grid(_csv(tmp_path, text), t_nominal=0.5, t_required=0.25)


@pytest.mark.parametrize("t_nom, t_req", [(0.0, 0.25), (NAN, 0.25), (0.5, NAN), (0.5, 0.0)])
def test_a55_invalid_reference_wall_raises(tmp_path, t_nom, t_req):
    """A55: zero/NaN reference wall must not force metal_loss_pct = 0."""
    with pytest.raises(ValueError):
        process_ut_grid(_csv(tmp_path, "0.4,0.4\n0.4,0.4\n"), t_nom, t_req)


def test_a55_complete_grid_unchanged(tmp_path):
    """A55: a complete finite grid keeps the existing summary."""
    r = process_ut_grid(_csv(tmp_path, "0.4,0.2\n0.4,0.4\n"), 0.5, 0.25)
    assert r["critical_points"] == 1 and r["below_required"] is True
    assert r["grid_shape"] == (2, 2)


# --- A56: unknown corrosion / default material ------------------------------------------------


@pytest.mark.parametrize("field", ["corrosion_depth_mm", "corrosion_length_mm",
                                   "outer_diameter_mm", "design_pressure_mpa"])
@pytest.mark.parametrize("value", [NAN, INF])
def test_a56_non_finite_input_raises(field, value):
    """A56: NaN corrosion depth must not read as a pristine pipe."""
    kwargs = dict(outer_diameter_mm=300.0, wall_thickness_mm=10.0,
                  design_pressure_mpa=5.0, material_grade="X65",
                  corrosion_depth_mm=0.0)
    kwargs[field] = value
    with pytest.raises(ValueError):
        PipelineInput(**kwargs)


def test_a56_omitted_material_grade_raises():
    """A56: material grade is not assumed."""
    with pytest.raises(ValueError, match="material_grade"):
        PipelineInput(300.0, 10.0, 5.0, corrosion_depth_mm=0.0)


def test_a56_unknown_corrosion_is_not_evaluated():
    """A56: omitted corrosion depth withholds the safe-pressure value."""
    r = pipeline_integrity(PipelineInput(300.0, 10.0, 5.0, material_grade="X65"))
    assert r.ffs_verdict == "not_evaluated"
    assert r.ffs_safe_pressure_mpa is None
    assert r.summary["has_corrosion"] is None


def test_a56_confirmed_no_corrosion_still_not_applicable():
    """A56: an explicit zero depth keeps the existing not_applicable result."""
    r = pipeline_integrity(PipelineInput(300.0, 10.0, 5.0, material_grade="X65",
                                         corrosion_depth_mm=0.0))
    assert r.ffs_verdict == "not_applicable"
    assert math.isclose(r.ffs_safe_pressure_mpa, 5.0)
