# ABOUTME: Tests for unified parametric study coordinator (WRK-256)
# ABOUTME: TDD-first: coordinator dispatches wall-thickness and fatigue sweeps, aggregates results

"""Tests for the unified parametric study coordinator.

Validates dispatch to wall-thickness and fatigue engines, combined sweep,
result aggregation, and the OrcaFlex stub path.
"""

from __future__ import annotations

import pytest
import pandas as pd

from digitalmodel.structural.parametric_coordinator import (
    StudyType,
    WallThicknessParams,
    FatigueParams,
    OrcaFlexParams,
    StudySpec,
    StudyResult,
    ParametricCoordinator,
    ORCAFLEX_AVAILABLE,
)


# ---------------------------------------------------------------------------
# Minimal valid parameter fixtures
# ---------------------------------------------------------------------------

def _wt_params() -> WallThicknessParams:
    return WallThicknessParams(
        wall_thicknesses=[0.010, 0.015, 0.020],
        outer_diameters=[0.27305],
        grades=["X65"],
        internal_pressures=[20e6],
        external_pressures=[5e6],
    )


def _fatigue_params() -> FatigueParams:
    histogram = pd.DataFrame({
        "range": [50.0, 100.0, 150.0],
        "count": [1e6, 1e5, 1e4],
    })
    return FatigueParams(
        histogram=histogram,
        scf_values=[1.0, 1.5],
        curves=[("DNV", "D")],
        thickness_values=[25.0, 32.0],
        dff_values=[1.0, 2.0],
    )


def _ofx_params() -> OrcaFlexParams:
    return OrcaFlexParams(water_depths=[100.0, 200.0])


# ===========================================================================
# StudyType enum
# ===========================================================================

class TestStudyType:
    def test_wall_thickness_member_exists(self):
        assert StudyType.WALL_THICKNESS is not None

    def test_fatigue_member_exists(self):
        assert StudyType.FATIGUE is not None

    def test_orcaflex_campaign_member_exists(self):
        assert StudyType.ORCAFLEX_CAMPAIGN is not None

    def test_combined_wt_fatigue_member_exists(self):
        assert StudyType.COMBINED_WT_FATIGUE is not None

    def test_all_expected_members_present(self):
        names = {m.name for m in StudyType}
        assert {"WALL_THICKNESS", "FATIGUE", "ORCAFLEX_CAMPAIGN", "COMBINED_WT_FATIGUE"}.issubset(names)


# ===========================================================================
# Parameter dataclasses
# ===========================================================================

class TestWallThicknessParams:
    def test_required_fields_accepted(self):
        p = _wt_params()
        assert p.wall_thicknesses == [0.010, 0.015, 0.020]
        assert p.grades == ["X65"]

    def test_default_code_is_dnv(self):
        from digitalmodel.structural.analysis.wall_thickness import DesignCode
        p = _wt_params()
        assert p.code == DesignCode.DNV_ST_F101

    def test_requires_nonempty_wall_thicknesses(self):
        with pytest.raises((ValueError, TypeError)):
            WallThicknessParams(
                wall_thicknesses=[],
                outer_diameters=[0.27305],
                grades=["X65"],
                internal_pressures=[20e6],
                external_pressures=[5e6],
            )


class TestFatigueParams:
    def test_required_fields_accepted(self):
        p = _fatigue_params()
        assert p.scf_values == [1.0, 1.5]

    def test_histogram_stored_as_dataframe(self):
        p = _fatigue_params()
        assert isinstance(p.histogram, pd.DataFrame)
        assert {"range", "count"}.issubset(p.histogram.columns)

    def test_requires_nonempty_curves(self):
        with pytest.raises((ValueError, TypeError)):
            FatigueParams(
                histogram=pd.DataFrame({"range": [50.0], "count": [1e6]}),
                scf_values=[1.0],
                curves=[],
                thickness_values=[25.0],
                dff_values=[1.0],
            )


class TestOrcaFlexParams:
    def test_required_water_depths_accepted(self):
        p = _ofx_params()
        assert p.water_depths == [100.0, 200.0]

    def test_optional_fields_default_to_none(self):
        p = _ofx_params()
        assert p.route_lengths is None
        assert p.tensions is None


# ===========================================================================
# StudySpec validation
# ===========================================================================

class TestStudySpec:
    def test_wt_spec_requires_wt_params(self):
        spec = StudySpec(study_type=StudyType.WALL_THICKNESS, wt_params=_wt_params())
        assert spec.study_type == StudyType.WALL_THICKNESS
        assert spec.wt_params is not None

    def test_fatigue_spec_requires_fatigue_params(self):
        spec = StudySpec(study_type=StudyType.FATIGUE, fatigue_params=_fatigue_params())
        assert spec.fatigue_params is not None

    def test_combined_spec_requires_both_param_sets(self):
        spec = StudySpec(
            study_type=StudyType.COMBINED_WT_FATIGUE,
            wt_params=_wt_params(),
            fatigue_params=_fatigue_params(),
        )
        assert spec.wt_params is not None
        assert spec.fatigue_params is not None

    def test_wt_spec_missing_wt_params_raises(self):
        with pytest.raises(ValueError):
            StudySpec(study_type=StudyType.WALL_THICKNESS)

    def test_fatigue_spec_missing_fatigue_params_raises(self):
        with pytest.raises(ValueError):
            StudySpec(study_type=StudyType.FATIGUE)

    def test_combined_spec_missing_fatigue_params_raises(self):
        with pytest.raises(ValueError):
            StudySpec(study_type=StudyType.COMBINED_WT_FATIGUE, wt_params=_wt_params())

    def test_orcaflex_spec_missing_params_raises(self):
        with pytest.raises(ValueError):
            StudySpec(study_type=StudyType.ORCAFLEX_CAMPAIGN)


# ===========================================================================
# StudyResult
# ===========================================================================

class TestStudyResult:
    def _make_wt_result(self) -> StudyResult:
        coord = ParametricCoordinator()
        spec = StudySpec(study_type=StudyType.WALL_THICKNESS, wt_params=_wt_params())
        return coord.run(spec)

    def _make_fatigue_result(self) -> StudyResult:
        coord = ParametricCoordinator()
        spec = StudySpec(study_type=StudyType.FATIGUE, fatigue_params=_fatigue_params())
        return coord.run(spec)

    def test_wt_result_has_study_type(self):
        r = self._make_wt_result()
        assert r.study_type == StudyType.WALL_THICKNESS

    def test_wt_result_has_dataframe(self):
        r = self._make_wt_result()
        assert isinstance(r.dataframe, pd.DataFrame)
        assert not r.dataframe.empty

    def test_wt_result_dataframe_has_max_utilisation(self):
        r = self._make_wt_result()
        assert "max_utilisation" in r.dataframe.columns

    def test_fatigue_result_has_dataframe(self):
        r = self._make_fatigue_result()
        assert isinstance(r.dataframe, pd.DataFrame)
        assert not r.dataframe.empty

    def test_fatigue_result_dataframe_has_damage(self):
        r = self._make_fatigue_result()
        assert "damage" in r.dataframe.columns

    def test_result_has_summary_dict(self):
        r = self._make_wt_result()
        assert isinstance(r.summary, dict)

    def test_result_summary_has_n_combinations(self):
        r = self._make_wt_result()
        assert "n_combinations" in r.summary

    def test_result_summary_n_combinations_correct(self):
        r = self._make_wt_result()
        assert r.summary["n_combinations"] == len(r.dataframe)

    def test_result_html_report_is_string(self):
        r = self._make_wt_result()
        assert isinstance(r.html_report, str)
        assert len(r.html_report) > 0

    def test_result_html_contains_title(self):
        r = self._make_wt_result()
        assert "Wall Thickness" in r.html_report


# ===========================================================================
# ParametricCoordinator — wall thickness dispatch
# ===========================================================================

class TestCoordinatorWallThickness:
    def test_run_returns_study_result(self):
        coord = ParametricCoordinator()
        spec = StudySpec(study_type=StudyType.WALL_THICKNESS, wt_params=_wt_params())
        result = coord.run(spec)
        assert isinstance(result, StudyResult)

    def test_dispatches_all_wall_thickness_combos(self):
        params = WallThicknessParams(
            wall_thicknesses=[0.010, 0.015],
            outer_diameters=[0.27305],
            grades=["X65"],
            internal_pressures=[20e6],
            external_pressures=[5e6],
        )
        coord = ParametricCoordinator()
        spec = StudySpec(study_type=StudyType.WALL_THICKNESS, wt_params=params)
        result = coord.run(spec)
        # 2 WT x 1 OD x 1 grade x 1 Pi x 1 Pe = 2 rows
        assert len(result.dataframe) == 2

    def test_result_contains_expected_columns(self):
        coord = ParametricCoordinator()
        spec = StudySpec(study_type=StudyType.WALL_THICKNESS, wt_params=_wt_params())
        result = coord.run(spec)
        expected = {"wall_thickness_mm", "max_utilisation", "is_safe", "governing_check"}
        assert expected.issubset(result.dataframe.columns)

    def test_summary_has_study_type(self):
        coord = ParametricCoordinator()
        spec = StudySpec(study_type=StudyType.WALL_THICKNESS, wt_params=_wt_params())
        result = coord.run(spec)
        assert result.summary["study_type"] == StudyType.WALL_THICKNESS.name


# ===========================================================================
# ParametricCoordinator — fatigue dispatch
# ===========================================================================

class TestCoordinatorFatigue:
    def test_run_returns_study_result(self):
        coord = ParametricCoordinator()
        spec = StudySpec(study_type=StudyType.FATIGUE, fatigue_params=_fatigue_params())
        result = coord.run(spec)
        assert isinstance(result, StudyResult)

    def test_result_dataframe_has_expected_columns(self):
        coord = ParametricCoordinator()
        spec = StudySpec(study_type=StudyType.FATIGUE, fatigue_params=_fatigue_params())
        result = coord.run(spec)
        expected = {"scf", "curve_label", "damage", "passes_dff"}
        assert expected.issubset(result.dataframe.columns)

    def test_summary_pass_fail_counts_are_integers(self):
        coord = ParametricCoordinator()
        spec = StudySpec(study_type=StudyType.FATIGUE, fatigue_params=_fatigue_params())
        result = coord.run(spec)
        assert isinstance(result.summary.get("n_pass"), int)
        assert isinstance(result.summary.get("n_fail"), int)

    def test_summary_pass_plus_fail_equals_total(self):
        coord = ParametricCoordinator()
        spec = StudySpec(study_type=StudyType.FATIGUE, fatigue_params=_fatigue_params())
        result = coord.run(spec)
        total = result.summary["n_combinations"]
        assert result.summary["n_pass"] + result.summary["n_fail"] == total

    def test_report_uses_the_sweep_reference_thickness(self):
        # The report recalculates each saved row; it must use the same reference.
        params = _fatigue_params()
        params.curves = [("API", "X")]
        params.reference_thickness_mm = 16.0
        spec = StudySpec(study_type=StudyType.FATIGUE, fatigue_params=params)
        result = ParametricCoordinator().run(spec)
        assert "<html" in result.html_report


# ===========================================================================
# ParametricCoordinator — combined WT+fatigue dispatch
# ===========================================================================

class TestCoordinatorCombined:
    def test_combined_returns_study_result(self):
        coord = ParametricCoordinator()
        spec = StudySpec(
            study_type=StudyType.COMBINED_WT_FATIGUE,
            wt_params=_wt_params(),
            fatigue_params=_fatigue_params(),
        )
        result = coord.run(spec)
        assert isinstance(result, StudyResult)

    def test_combined_dataframe_has_both_domains(self):
        coord = ParametricCoordinator()
        spec = StudySpec(
            study_type=StudyType.COMBINED_WT_FATIGUE,
            wt_params=_wt_params(),
            fatigue_params=_fatigue_params(),
        )
        result = coord.run(spec)
        assert "max_utilisation" in result.dataframe.columns
        assert "damage" in result.dataframe.columns

    def test_combined_summary_has_both_domain_keys(self):
        coord = ParametricCoordinator()
        spec = StudySpec(
            study_type=StudyType.COMBINED_WT_FATIGUE,
            wt_params=_wt_params(),
            fatigue_params=_fatigue_params(),
        )
        result = coord.run(spec)
        assert "wt_n_combinations" in result.summary
        assert "fatigue_n_combinations" in result.summary

    def test_combined_html_mentions_both_studies(self):
        coord = ParametricCoordinator()
        spec = StudySpec(
            study_type=StudyType.COMBINED_WT_FATIGUE,
            wt_params=_wt_params(),
            fatigue_params=_fatigue_params(),
        )
        result = coord.run(spec)
        assert "Wall Thickness" in result.html_report
        assert "Fatigue" in result.html_report


# ===========================================================================
# ParametricCoordinator — OrcaFlex stub / availability
# ===========================================================================

class TestCoordinatorOrcaFlex:
    def test_orcaflex_available_flag_is_bool(self):
        assert isinstance(ORCAFLEX_AVAILABLE, bool)

    def test_orcaflex_spec_without_availability_raises_or_stubs(self):
        """When OrcFxAPI is absent the coordinator must either raise
        OrcaFlexUnavailableError or return a stub StudyResult with
        a 'stubbed' flag in summary."""
        coord = ParametricCoordinator()
        spec = StudySpec(
            study_type=StudyType.ORCAFLEX_CAMPAIGN, ofx_params=_ofx_params()
        )
        if ORCAFLEX_AVAILABLE:
            # If OrcFxAPI is present the call should not crash
            result = coord.run(spec)
            assert isinstance(result, StudyResult)
        else:
            from digitalmodel.structural.parametric_coordinator import (
                OrcaFlexUnavailableError,
            )
            with pytest.raises(OrcaFlexUnavailableError):
                coord.run(spec)

    def test_stub_error_message_mentions_orcaflex(self):
        if ORCAFLEX_AVAILABLE:
            pytest.skip("OrcFxAPI is present; stub path not tested here")
        from digitalmodel.structural.parametric_coordinator import (
            OrcaFlexUnavailableError,
        )
        coord = ParametricCoordinator()
        spec = StudySpec(
            study_type=StudyType.ORCAFLEX_CAMPAIGN, ofx_params=_ofx_params()
        )
        with pytest.raises(OrcaFlexUnavailableError, match="OrcFxAPI"):
            coord.run(spec)


# ===========================================================================
# ParametricCoordinator — unknown study type
# ===========================================================================

class TestCoordinatorInvalidInput:
    def test_unknown_study_type_raises_value_error(self):
        """Passing an unrecognised study_type must fail fast."""
        coord = ParametricCoordinator()
        # Monkeypatching StudySpec to bypass validation:
        spec = StudySpec.__new__(StudySpec)
        object.__setattr__(spec, "study_type", "NONEXISTENT_TYPE")
        object.__setattr__(spec, "wt_params", None)
        object.__setattr__(spec, "fatigue_params", None)
        object.__setattr__(spec, "ofx_params", None)
        with pytest.raises((ValueError, AttributeError, KeyError)):
            coord.run(spec)


@pytest.mark.parametrize("field,values", [
    ("internal_pressures", [10e6, float("nan")]),
    ("bending_moments", []),
    ("wall_thicknesses", [0, 0.010]),
])
def test_wall_sweep_cannot_silently_lose_cases(field, values):
    # With every other axis fixed, two pressures require two rows.
    args = dict(wall_thicknesses=[0.010], outer_diameters=[0.27305], grades=["X65"],
                internal_pressures=[10e6], external_pressures=[0])
    with pytest.raises(ValueError):
        params = WallThicknessParams(**(args | {field: values}))
        ParametricCoordinator().run(StudySpec(StudyType.WALL_THICKNESS, wt_params=params))


def _single_fatigue_case(**overrides):
    args = dict(histogram=pd.DataFrame({"range": [100.0], "count": [1e7]}),
                scf_values=[1.0], curves=[("DNV", "D")], thickness_values=[25.0],
                dff_values=[1.0])
    params = FatigueParams(**(args | overrides))
    spec = StudySpec(StudyType.FATIGUE, fatigue_params=params)
    return ParametricCoordinator().run(spec)


def test_fatigue_single_bin_fails_at_unit_factors():
    # D in air, 100 MPa above the knee. N = 10^12.164 / 100^3.
    result = _single_fatigue_case()
    assert result.dataframe.damage.iloc[0] == pytest.approx(1e7 * 100**3 / 10**12.164)
    assert result.summary["n_fail"] == 1


@pytest.mark.parametrize("field,values", [
    ("dff_values", [0]), ("dff_values", [-1]), ("scf_values", [False]),
    ("scf_values", [0]), ("thickness_values", [True]), ("scf_values", []),
])
def test_invalid_fatigue_sweep_axis(field, values):
    with pytest.raises((TypeError, ValueError), match=field):
        _single_fatigue_case(**{field: values})


@pytest.mark.parametrize("ranges,counts", [([], []), ([True], [1e7])])
def test_invalid_fatigue_histogram(ranges, counts):
    with pytest.raises((ValueError, TypeError), match="histogram"):
        _single_fatigue_case(histogram=pd.DataFrame({"range": ranges, "count": counts}))


@pytest.mark.parametrize("ratio,flag,expected", [
    (1.2, "False", "FAIL"), (1.2, True, "FAIL"), (0.9, "FAIL", "not evaluated"),
    (pd.NA, True, "not evaluated"), (0.9, pd.NA, "not evaluated"),
    ("n/a", True, "not evaluated"), (False, True, "not evaluated"), (-1, True, "not evaluated"),
    (1.0, True, "PASS"), (0.8, False, "FAIL"),
])
def test_wall_report_requires_valid_utilisation_and_verdict(ratio, flag, expected):
    from digitalmodel.structural.parametric_report import build_wt_html

    data = pd.DataFrame({"max_utilisation": [ratio], "is_safe": [flag]})
    assert f"<td>{expected}</td>" in build_wt_html(data, "Wall")
    assert "PASS" not in build_wt_html(data.drop(columns="max_utilisation"), "Wall")


@pytest.mark.parametrize("fields", [
    {"wall_thickness_mm": 0}, {"wall_thickness_mm": None},
    {"outer_diameter_mm": 20},  # ID = 20 - 2 * 10 = 0 mm
    {"internal_pressure_MPa": -1}, {"external_pressure_MPa": float("nan")},
    {"util_collapse": float("nan")},
])
def test_wall_report_withholds_pass_for_invalid_sweep_data(fields):
    from digitalmodel.structural.parametric_report import build_wt_html

    row = dict(wall_thickness_mm=10, outer_diameter_mm=100, max_utilisation=0.8, is_safe=True)
    html = build_wt_html(pd.DataFrame([row | fields]), "Wall")
    assert "PASS" not in html and "not evaluated" in html


def test_wall_report_shows_governing_check_above_summary():
    from digitalmodel.structural.parametric_report import build_wt_html

    # max(0.8, 1.3) = 1.3, 30% over the limit.
    row = dict(util_burst=0.8, util_collapse=1.3, max_utilisation=0.8,
               governing_check="burst", is_safe=True)
    html = build_wt_html(pd.DataFrame([row]), "Wall")
    assert "1.3000" in html and "collapse" in html and "FAIL" in html


@pytest.mark.parametrize("column,first,last", [
    ("util_collapse", 1.3, 0.9),
    ("util_collapse", 0.9, 1.3),
    ("is_safe", False, True),
    ("max_utilisation", 1.3, 0.8),
    ("wall_thickness_mm", 0, 10),
    ("external_pressure_MPa", float("nan"), 0),
])
def test_wall_report_rejects_duplicate_columns(column, first, last):
    from digitalmodel.structural.parametric_report import build_wt_html

    # A later cell must never hide an overload, failed verdict or invalid input.
    row = {"max_utilisation": 0.8, "is_safe": True}
    row.pop(column, None)
    data = pd.DataFrame([[*row.values(), first, last]], columns=[*row, column, column])
    with pytest.raises(ValueError, match=f"Duplicate wall column.*{column}"):
        build_wt_html(data, "Wall")


@pytest.mark.parametrize("title", [None, True, "  "])
def test_wall_report_requires_a_title(title):
    from digitalmodel.structural.parametric_report import build_wt_html

    with pytest.raises(ValueError, match="title"):
        build_wt_html(pd.DataFrame(), title)


def test_wall_report_requires_a_dataframe():
    from digitalmodel.structural.parametric_report import build_wt_html

    with pytest.raises(TypeError, match="DataFrame"):
        build_wt_html(None, "Wall")
