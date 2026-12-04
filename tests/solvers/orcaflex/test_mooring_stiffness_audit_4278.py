"""Mechanics regressions for the mooring stiffness and restoring audit."""

from runpy import run_module
from types import SimpleNamespace
from unittest.mock import MagicMock, patch
import sys

import numpy as np
import pandas as pd
import pytest

from digitalmodel.floating_wind.screening import (
    LoadCase,
    ScreeningCriteria,
    _mooring_check,
)
from digitalmodel.solvers.orcaflex.mooring_analysis.comprehensive_analysis.stiffness import (
    StiffnessAnalyzer,
    StiffnessCalculationError,
)
from digitalmodel.solvers.orcaflex.mooring_analysis.natural_periods import (
    NaturalPeriodAnalyzer,
    VesselMassProperties,
)


@pytest.fixture(scope="module")
def line_stiffness():
    # Isolate the solver/file I/O imports. The DataFrame calculation runs in full.
    dependencies = (
        "assetutilities.common.file_management",
        "assetutilities.common.utilities",
        "digitalmodel.solvers.orcaflex.all_vars",
        "digitalmodel.solvers.orcaflex.orcaflex_preprocess",
        "digitalmodel.solvers.orcaflex.orcaflex_utilities",
        "digitalmodel.solvers.orcaflex.visualization",
    )
    with patch.dict(sys.modules, {name: MagicMock() for name in dependencies}):
        mooring = run_module("digitalmodel.solvers.orcaflex.mooring")["Mooring"]()
    return mooring.calculate_mooring_stiffness_3d


def line(fx, fy, tension, **components):
    return dict(
        ObjectName="line",
        line_EA=10000.0,
        line_length=100.0,
        current_tension=tension,
        end_Gx_force=fx,
        end_Gy_force=fy,
        **components,
    )


def test_opposed_taut_lines_add_surge_stiffness(line_stiffness, tmp_path):
    rows = [line(fx, 0.0, 100.0, end_Gz_force=0.0) for fx in (-100.0, 100.0)]
    result = line_stiffness(
        pd.DataFrame(rows),
        {"Analysis": {"result_folder": tmp_path}},
        {"yml": "opposed.yml"},
    )
    expected = 2 * (10000.0 / 100.0)
    saved = pd.read_csv(tmp_path / "opposed_mooring_stiffness_summary.csv").iloc[0]
    for summary in (result["summary"], saved):
        assert summary["K_xx_total"] == pytest.approx(expected)
        assert summary["K_xx_net_basis"] == "directional imbalance (+X minus -X)"
        assert summary["K_xx_net"] == 0.0


@pytest.mark.parametrize("dtype", [float, object])
def test_missing_vertical_sign_preserves_known_terms(line_stiffness, dtype):
    # A downward measured force and an unsigned force magnitude on another line.
    rows = [line(3.0, 0.0, 5.0, end_Gz_force=-4.0), line(3.0, 0.0, 5.0)]
    frame = pd.DataFrame(rows)
    force_columns = ["current_tension", "end_Gx_force", "end_Gy_force", "end_Gz_force"]
    result = line_stiffness(frame.astype(dict.fromkeys(force_columns, dtype)))
    detail = result["stiffness_df"]
    assert detail.at[0, "k_xz"] == pytest.approx(100 * (3 / 5) * (-4 / 5))
    assert pd.isna(detail.at[1, "Fz"])
    assert pd.isna(detail.at[1, "k_xz"])
    summary = result["summary"]
    assert pd.isna(summary["K_xz_total"])
    assert summary["K_yz_total"] == 0.0
    assert summary["K_zz_total"] == pytest.approx(2 * 100 * (4 / 5) ** 2)


def test_measured_zero_vertical_force_is_preserved(line_stiffness):
    row = line(3.0, 0.0, 5.0, end_Gz_force=0.0)
    result = line_stiffness(pd.DataFrame([row]))
    assert result["stiffness_df"].at[0, "Fz"] == 0.0
    assert result["summary"]["K_xz_total"] == 0.0


def test_inconsistent_force_magnitude_leaves_heave_unknown(line_stiffness):
    result = line_stiffness(pd.DataFrame([line(6.0, 0.0, 5.0)]))
    assert pd.isna(result["summary"]["K_zz_total"])
    assert pd.isna(result["summary"]["T_heave"])


def test_axial_projection_basis_in_detail_and_summary(line_stiffness, tmp_path):
    row = line(100.0, 0.0, 100.0, end_Gz_force=0.0)
    result = line_stiffness(
        pd.DataFrame([row]),
        {"Analysis": {"result_folder": tmp_path}},
        {"yml": "taut.yml"},
    )
    # The transverse axial projection vanishes. The full transverse tangent is T/L.
    summary = result["summary"]
    assert summary["K_yy_total"] == 0.0
    assert summary["stiffness_basis"] == "axial contribution only"
    for kind in ("analysis", "summary"):
        saved = pd.read_csv(tmp_path / f"taut_mooring_stiffness_{kind}.csv")
        assert saved.at[0, "stiffness_basis"] == summary["stiffness_basis"]


def test_six_dof_requires_coupling_blocks():
    row = dict(k_x=100.0, k_y=0.0, k_z=0.0, k_rz=400.0)
    with pytest.raises(StiffnessCalculationError):
        StiffnessAnalyzer().compute_stiffness_matrix(
            SimpleNamespace(raw_dataframe=pd.DataFrame([row]))
        )


def test_six_dof_preserves_fairlead_coupling():
    row = dict.fromkeys(
        (
            "k_x",
            "k_y",
            "k_z",
            "k_xy",
            "k_xz",
            "k_yz",
            "k_rx",
            "k_ry",
            "k_rz",
            "k_rx_ry",
            "k_rx_rz",
            "k_ry_rz",
        ),
        0.0,
    )
    row.update({f"k_{t}_{r}": 0.0 for t in ("x", "y", "z") for r in ("rx", "ry", "rz")})
    row.update(k_x=100.0, k_x_rz=-200.0, k_rz=400.0)
    data = SimpleNamespace(raw_dataframe=pd.DataFrame([row]))
    arm = [1.0, 0.0, 0.0, 0.0, 0.0, -2.0]
    np.testing.assert_allclose(
        StiffnessAnalyzer().compute_stiffness_matrix(data), 100.0 * np.outer(arm, arm)
    )
    data.raw_dataframe.loc[0, "k_x_rz"] = np.nan
    with pytest.raises(StiffnessCalculationError):
        StiffnessAnalyzer().compute_stiffness_matrix(data)


def test_translation_only_is_three_dof():
    data = SimpleNamespace(
        raw_dataframe=pd.DataFrame([dict(k_x=100.0, k_y=0.0, k_z=0.0)])
    )
    matrix = StiffnessAnalyzer(include_rotational=False).compute_stiffness_matrix(data)
    np.testing.assert_array_equal(matrix, np.diag([100.0, 0.0, 0.0]))


@pytest.mark.parametrize("stiffness", [-10.0, 0.0, np.nan, np.inf, -np.inf])
def test_offset_requires_finite_positive_stiffness(stiffness):
    load = LoadCase(name="steady", hs_m=1.0, tp_s=8.0, steady_load_kN=100.0)
    with pytest.raises(ValueError, match="stiffness"):
        criteria = ScreeningCriteria(
            mooring_stiffness_kN_per_m=stiffness, max_offset_m=1.0
        )
        _mooring_check(load, criteria)


def test_offset_compares_displacement_magnitude():
    load = LoadCase(name="reverse", hs_m=1.0, tp_s=8.0)
    load.steady_load_kN = -100.0  # Exercise the check with a reversed load.
    criteria = ScreeningCriteria(mooring_stiffness_kN_per_m=10.0, max_offset_m=1.0)
    result = _mooring_check(load, criteria)
    assert result.value == 10.0
    assert result.margin == -9.0
    assert not result.passed


@pytest.mark.parametrize(
    ("coupled", "band"), [(True, None), (True, (0.25, 0.4)), (False, None)]
)
def test_negative_eigenvalue_has_no_oscillation_period(coupled, band):
    analyzer = NaturalPeriodAnalyzer()
    analyzer.set_vessel_properties(
        VesselMassProperties(1.0, 1.0, 1.0, 1.0, added_mass_factor=1.0)
    )
    analyzer.set_stiffness_matrix(
        np.diag([-1000.0, 4000.0, 0.0, 9000.0, 16000.0, 25000.0])
    )
    result = analyzer.calculate_natural_periods(
        include_coupling=coupled, frequency_range=band
    )
    assert np.isnan(result.surge)
    assert result.unstable_eigenvalues == pytest.approx((-1.0,))
    assert result.sway == pytest.approx(np.pi)
    assert np.isinf(result.heave)


def test_off_diagonal_coupling_exposes_unstable_mode():
    analyzer = NaturalPeriodAnalyzer()
    analyzer.set_vessel_properties(
        VesselMassProperties(1.0, 1.0, 1.0, 1.0, added_mass_factor=1.0)
    )
    matrix = np.diag([1000.0, 1000.0, 0.0, 9000.0, 16000.0, 25000.0])
    matrix[0, 1] = matrix[1, 0] = 2000.0
    analyzer.set_stiffness_matrix(matrix)
    result = analyzer.calculate_natural_periods()
    assert result.unstable_eigenvalues == pytest.approx((-1.0,))
    assert np.isnan([result.surge, result.sway]).sum() == 1
    assert np.nanmax([result.surge, result.sway]) == pytest.approx(
        2 * np.pi / np.sqrt(3)
    )
