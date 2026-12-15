"""Mechanics regressions for the mooring stiffness and restoring audit."""

from importlib.util import find_spec
from runpy import run_module
from types import ModuleType, SimpleNamespace
from unittest.mock import MagicMock, patch
import sys
import warnings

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


MOORING_MODULE = "digitalmodel.solvers.orcaflex.mooring"


def _load_mooring():
    # Isolate the solver/file I/O imports. The DataFrame calculation runs in full.
    # run_module re-executes the module against the mocks even when another test
    # already imported it; a plain import would return that cached copy.
    dependencies = (
        "assetutilities.common.file_management",
        "assetutilities.common.utilities",
        "digitalmodel.solvers.orcaflex.all_vars",
        "digitalmodel.solvers.orcaflex.orcaflex_preprocess",
        "digitalmodel.solvers.orcaflex.orcaflex_utilities",
        "digitalmodel.solvers.orcaflex.visualization",
    )
    with patch.dict(sys.modules, {name: MagicMock() for name in dependencies}):
        # Remove only the cached target while loading against isolated imports.
        # patch.dict restores the previous entry on exit, including on failure.
        sys.modules.pop(MOORING_MODULE, None)
        return run_module(MOORING_MODULE)["Mooring"]()


@pytest.fixture(scope="module")
def mooring():
    return _load_mooring()


def test_loader_restores_cached_module_without_importing_it(monkeypatch):
    cached = ModuleType(MOORING_MODULE)
    cached.__spec__ = find_spec(MOORING_MODULE)
    binding = sys.modules.get("OrcFxAPI")
    original_run_module = run_module

    def checked_run_module(name):
        assert name not in sys.modules
        return original_run_module(name)

    monkeypatch.setitem(_load_mooring.__globals__, "run_module", checked_run_module)
    with patch.dict(sys.modules, {MOORING_MODULE: cached}):
        with warnings.catch_warnings():
            warnings.simplefilter("error")
            loaded = _load_mooring()
        assert callable(loaded.calculate_mooring_stiffness_3d)
        assert sys.modules[MOORING_MODULE] is cached
    assert sys.modules.get("OrcFxAPI") is binding


@pytest.fixture(scope="module")
def line_stiffness(mooring):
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
    row = line(3.0, 4.0, 5.0, end_Gz_force=0.0)
    result = line_stiffness(pd.DataFrame([row]))
    assert result["stiffness_df"].at[0, "Fz"] == 0.0
    assert result["summary"]["K_xz_total"] == 0.0
    assert sum(result["summary"][f"K_{axis}{axis}_total"] for axis in "xyz") == pytest.approx(100)


def test_inconsistent_measured_force_flags_line_and_totals(line_stiffness):
    rows = [line(3.0, 0.0, 5.0, end_Gz_force=0.0),
            line(3.0, 4.0, 5.0, end_Gz_force=0.0)]
    result = line_stiffness(pd.DataFrame(rows))
    detail = result["stiffness_df"]
    assert detail.at[0, "Fz"] == 0.0
    assert detail.loc[0, ["k_x", "k_y", "k_z", "k_xy", "k_xz", "k_yz"]].isna().all()
    assert detail["inconsistent_force_projection"].tolist() == [True, False]
    assert detail.at[1, "k_x"] == pytest.approx(36)
    for term in ("xx", "yy", "zz", "xy", "xz", "yz"):
        assert pd.isna(result["summary"][f"K_{term}_total"])
    for mode in ("surge", "sway", "heave"):
        assert pd.isna(result["summary"][f"T_{mode}"])


@pytest.mark.parametrize("scale", [1.0, 1e-9])
def test_horizontal_force_roundoff_with_missing_vertical(line_stiffness, scale):
    row = line(0.3 * scale, 0.4 * scale, 0.5 * scale)
    tilted = line(0.3 * scale, 0.0, 0.5 * scale)
    for dtype in (np.float64, np.float32):
        frame = pd.DataFrame([row, tilted]).astype(
            dict.fromkeys(["current_tension", "end_Gx_force", "end_Gy_force"], dtype)
        )
        detail = line_stiffness(frame)["stiffness_df"]
        assert detail.at[0, "Fz"] == 0.0
        for term in ("k_z", "k_xz", "k_yz"):
            assert detail.at[0, term] == 0.0
        assert detail.at[0, "k_x"] == pytest.approx(36)
        assert pd.isna(detail.at[1, "Fz"])
        assert detail.at[1, "k_z"] == pytest.approx(64)


@pytest.mark.filterwarnings("ignore:errors='ignore' is deprecated:FutureWarning")
def test_pretension_accepts_missing_vertical_static_column(mooring, monkeypatch, tmp_path):
    target = pd.DataFrame([dict(ObjectName="line", line_length=[100.0], line_EA=[10000.0],
                                target_tension=5.0, calculated_length=100.0, tolerance=1.0,
                                section_to_be_modified=0)])
    monkeypatch.setattr(mooring, "get_target_pretension", lambda cfg, group: target.copy(deep=True))
    monkeypatch.setattr(mooring, "prepare_includefile_for_all_lines", lambda *args: None)
    static = pd.DataFrame([{"ObjectName": "line", "Effective tension": 5.0,
                            "Arc length": 100.0, "End GX force": 3.0, "End GY force": 0.0}])
    result = mooring.mooring_pre_tension_analysis(
        {"Analysis": {"result_folder": tmp_path}}, {"target_pretension": {"tolerance": 1.0}},
        {"yml": "line.yml"}, {"StaticResult": {"Line": static}},
    )
    summary = result["stiffness_analysis"]["summary"]
    assert pd.isna(result["target_pre_tension_df"].at[0, "end_Gz_force"])
    assert pd.isna(summary["K_xz_total"])
    assert summary["K_zz_total"] == pytest.approx(64)
    assert summary["K_yz_total"] == 0.0

    # The entry point rounds forces to four decimals before projecting.
    static["End GX force"] = np.sqrt(2)
    static["End GY force"] = np.sqrt(3)
    static["End GZ force"] = np.sqrt(20)
    rounded = mooring.mooring_pre_tension_analysis(
        {"Analysis": {"result_folder": tmp_path}}, {"target_pretension": {"tolerance": 1.0}},
        {"yml": "line.yml"}, {"StaticResult": {"Line": static}},
    )["stiffness_analysis"]
    assert not rounded["stiffness_df"].at[0, "inconsistent_force_projection"]
    assert rounded["summary"]["K_xx_total"] == pytest.approx(100 * (round(np.sqrt(2), 4) / 5)**2)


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


def run_pretension(mooring, monkeypatch, tmp_path, forces):
    target = pd.DataFrame([dict(ObjectName="line", line_length=[100.0], line_EA=[10000.0],
                                target_tension=forces["Effective tension"],
                                calculated_length=100.0, tolerance=1.0,
                                section_to_be_modified=0)])
    monkeypatch.setattr(mooring, "get_target_pretension",
                        lambda cfg, group: target.copy(deep=True))
    monkeypatch.setattr(mooring, "prepare_includefile_for_all_lines", lambda *args: None)
    static = pd.DataFrame([dict(ObjectName="line", **{"Arc length": 100.0}, **forces)])
    return mooring.mooring_pre_tension_analysis(
        {"Analysis": {"result_folder": tmp_path}}, {"target_pretension": {"tolerance": 1.0}},
        {"yml": "line.yml"}, {"StaticResult": {"Line": static}},
    )


@pytest.mark.filterwarnings("ignore:errors='ignore' is deprecated:FutureWarning")
def test_rounded_pretension_survives_csv_round_trip(mooring, monkeypatch, tmp_path):
    # Finding 2: the rounding precision must not live only in DataFrame.attrs.
    result = run_pretension(mooring, monkeypatch, tmp_path, {
        "Effective tension": 5.0, "End GX force": np.sqrt(2),
        "End GY force": np.sqrt(3), "End GZ force": np.sqrt(20)})
    expected = 100 * (round(np.sqrt(2), 4) / 5) ** 2
    assert result["stiffness_analysis"]["summary"]["K_xx_total"] == pytest.approx(expected)
    reloaded = mooring.calculate_mooring_stiffness_3d(
        pd.read_csv(tmp_path / "line_pretension_analysis.csv")
    )
    assert not reloaded["stiffness_df"].at[0, "inconsistent_force_projection"]
    assert reloaded["summary"]["K_xx_total"] == pytest.approx(expected)


@pytest.mark.filterwarnings("ignore:errors='ignore' is deprecated:FutureWarning")
def test_rounded_horizontal_line_without_vertical_has_zero_vertical_terms(
        mooring, monkeypatch, tmp_path):
    # Finding 3: a horizontal 1 kN line along (3, 2), Fz omitted, rounded before projection.
    direction = np.array([3.0, 2.0]) / np.sqrt(13.0)
    result = run_pretension(mooring, monkeypatch, tmp_path, {
        "Effective tension": 1.0, "End GX force": direction[0], "End GY force": direction[1]})
    summary = result["stiffness_analysis"]["summary"]
    for term in ("zz", "xz", "yz"):
        assert summary[f"K_{term}_total"] == 0.0


def test_horizontal_force_above_tension_is_flagged_without_vertical(line_stiffness):
    # Finding 4: |F_h| = 6 kN exceeds T = 5 kN with Fz absent.
    result = line_stiffness(pd.DataFrame([line(6.0, 0.0, 5.0)]))
    assert result["stiffness_df"].at[0, "inconsistent_force_projection"]
    assert pd.isna(result["summary"]["K_xx_total"])


def test_force_precision_from_legacy_frame_attrs(line_stiffness):
    frame = pd.DataFrame([line(1.4142, 1.7321, 5.0, end_Gz_force=4.4721)])
    frame.attrs["force_rounding_decimals"] = 4
    result = line_stiffness(frame)
    assert result["summary"]["K_xx_total"] == pytest.approx(100 * (1.4142 / 5) ** 2)


def test_force_precision_column_takes_precedence_over_attrs(line_stiffness):
    frame = pd.DataFrame([line(0.9998, 0.0120, 1.0, force_rounding_decimals=4)])
    frame.attrs["force_rounding_decimals"] = 3
    result = line_stiffness(frame)
    assert result["summary"]["K_zz_total"] == pytest.approx(0.025596)


def test_rounded_horizontal_force_requires_vertical_component(line_stiffness):
    frame = pd.DataFrame([line(0.9998, 0.0120, 1.0, force_rounding_decimals=4)])
    result = line_stiffness(frame)
    assert result["summary"]["K_zz_total"] == pytest.approx(0.025596)
    assert np.isfinite(result["summary"]["T_heave"])
    assert pd.isna(result["stiffness_df"].at[0, "Fz"])


def test_rounded_horizontal_force_cannot_fit_tension(line_stiffness):
    frame = pd.DataFrame([line(1.0001, 0.0080, 1.0, force_rounding_decimals=4)])
    result = line_stiffness(frame)
    assert result["stiffness_df"].at[0, "inconsistent_force_projection"]
    for term in ("xx", "yy", "zz", "xy", "xz", "yz"):
        assert pd.isna(result["summary"][f"K_{term}_total"])


def test_float32_resolved_vertical_component(line_stiffness):
    fx = np.float32(0.9999993)
    frame = pd.DataFrame([line(fx, np.float32(0), np.float32(1))])
    result = line_stiffness(frame)
    k_zz = 100 * (1 - float(fx)**2)
    assert result["summary"]["K_zz_total"] == pytest.approx(k_zz)
    assert result["summary"]["T_heave"] == pytest.approx(2 * np.pi * np.sqrt(10000 / k_zz))
    assert pd.isna(result["stiffness_df"].at[0, "Fz"])


def test_float16_roundoff_preserves_heave(line_stiffness):
    frame = pd.DataFrame([line(np.float16(190), np.float16(0), np.float16(200))])
    summary = line_stiffness(frame)["summary"]
    assert summary["K_zz_total"] == pytest.approx(9.75, rel=float(np.finfo(np.float16).eps))
    assert np.isfinite(summary["T_heave"])


def test_four_decimal_horizontal_line_with_mixed_dtypes(line_stiffness):
    frame = pd.DataFrame([line(np.float32(1.0001), 0.0, 1.0001, force_rounding_decimals=4)])
    result = line_stiffness(frame)
    assert result["summary"]["K_xx_total"] == pytest.approx(100)
    for term in ("yy", "zz", "xy", "xz", "yz"):
        assert result["summary"][f"K_{term}_total"] == 0.0


def test_measured_zero_vertical_flags_rounded_component_above_tension(line_stiffness):
    frame = pd.DataFrame([line(1.0001, 0.0, 1.0, end_Gz_force=0.0, force_rounding_decimals=4)])
    result = line_stiffness(frame)
    assert result["stiffness_df"].at[0, "Fz"] == 0.0
    assert result["stiffness_df"].at[0, "inconsistent_force_projection"]
    for term in ("xx", "yy", "zz", "xy", "xz", "yz"):
        assert pd.isna(result["summary"][f"K_{term}_total"])


@pytest.mark.parametrize(("fx", "fy"), [(1.0001, 0.0), (0.0, -1.0001)])
def test_rounded_component_exceeds_tension_by_one_unit(line_stiffness, fx, fy):
    frame = pd.DataFrame([line(fx, fy, 1.0, force_rounding_decimals=4)])
    result = line_stiffness(frame)
    assert result["stiffness_df"].at[0, "inconsistent_force_projection"]
    assert pd.isna(result["stiffness_df"].at[0, "Fz"])
    for term in ("xx", "yy", "zz", "xy", "xz", "yz"):
        assert pd.isna(result["summary"][f"K_{term}_total"])


def test_unsigned_inconsistent_projection_has_unknown_heave(line_stiffness):
    frame = pd.DataFrame([line(np.uint16(6), np.uint16(0), np.uint16(5))])
    result = line_stiffness(frame)
    assert result["stiffness_df"].at[0, "inconsistent_force_projection"]
    assert pd.isna(result["summary"]["K_zz_total"])
    assert pd.isna(result["summary"]["T_heave"])


@pytest.mark.parametrize("dtype", [np.int16, np.uint16])
def test_integer_squares_preserve_valid_heave(line_stiffness, dtype):
    frame = pd.DataFrame([line(dtype(300), dtype(0), dtype(500))])
    result = line_stiffness(frame)
    assert result["summary"]["K_zz_total"] == pytest.approx(64)


@pytest.mark.parametrize("length", [0.0, -1.0])
def test_nonpositive_line_length_has_no_axial_stiffness(line_stiffness, length):
    row = line(0.9998, 0.0120, 1.0, force_rounding_decimals=4)
    row["line_length"] = length
    detail = line_stiffness(pd.DataFrame([row]))["stiffness_df"]
    assert pd.isna(detail.at[0, "k_axial"])


@pytest.mark.parametrize(
    ("fx", "tension"),
    [
        (np.float32(2000.0008), 2000.0008),  # review of d4465942 (Claude)
        (np.float32(2050.0004), 2050.0004),  # review of d4465942 (Codex)
        (2000.0003, np.float32(2000.0003)),  # float32 tension, review (Claude)
    ],
)
def test_float32_storage_does_not_exceed_rounded_tension(line_stiffness, fx, tension):
    # Float32 storage error above half a unit at four decimals must not be
    # read as |Fx| > T for one four-decimal measurement.
    frame = pd.DataFrame([line(fx, 0.0, tension, force_rounding_decimals=4)])
    summary = line_stiffness(frame)["summary"]
    assert summary["K_xx_total"] == pytest.approx(100)
    for term in ("yy", "zz", "xy", "xz", "yz"):
        assert summary[f"K_{term}_total"] == 0.0


def test_one_unit_excess_still_flagged_at_large_tension(line_stiffness):
    frame = pd.DataFrame([line(2000.0009, 0.0, 2000.0008, force_rounding_decimals=4)])
    summary = line_stiffness(frame)["summary"]
    assert pd.isna(summary["K_xx_total"])


def assert_flagged_with_unknown_totals(result, row=0):
    assert result["stiffness_df"].at[row, "inconsistent_force_projection"]
    for term in ("xx", "yy", "zz", "xy", "xz", "yz"):
        assert pd.isna(result["summary"][f"K_{term}_total"])


@pytest.mark.parametrize("fz", [1.0001, -1.0001])
def test_measured_vertical_component_above_tension_is_flagged(line_stiffness, fz):
    # Review of e8b0401f (P2): K_zz_total was 100.020001 kN/m for a 100 kN/m line.
    frame = pd.DataFrame([line(0.0, 0.0, 1.0, end_Gz_force=fz, force_rounding_decimals=4)])
    assert_flagged_with_unknown_totals(line_stiffness(frame))


def test_float32_measured_vertical_within_tension_passes(line_stiffness):
    frame = pd.DataFrame([line(0.0, 0.0, 2000.0008, end_Gz_force=np.float32(2000.0008),
                               force_rounding_decimals=4)])
    result = line_stiffness(frame)
    assert not result["stiffness_df"].at[0, "inconsistent_force_projection"]
    assert result["summary"]["K_zz_total"] == pytest.approx(100)
    for term in ("xx", "yy", "xy", "xz", "yz"):
        assert result["summary"][f"K_{term}_total"] == 0.0


@pytest.mark.parametrize("tension", [0.0, np.nan, np.inf, -np.inf, -5.0])
@pytest.mark.parametrize("fx", [0.0, 3.0])
def test_nonpositive_or_nonfinite_tension_is_flagged(line_stiffness, tension, fx, caplog):
    # Review of e8b0401f (P3): infinite T with finite Fx and omitted Fz added zero.
    rows = [line(3.0, 0.0, 5.0, end_Gz_force=-4.0), line(fx, 0.0, tension)]
    rows[1]["ObjectName"] = "invalid-line"
    log = line_stiffness.__globals__["logger"]
    sink = log.add(caplog.handler, level="WARNING", format="{message}")
    try:
        result = line_stiffness(pd.DataFrame(rows))
    finally:
        log.remove(sink)
    detail = result["stiffness_df"]
    assert not detail.at[0, "inconsistent_force_projection"]
    assert_flagged_with_unknown_totals(result, row=1)
    reason = "tension is not finite" if not np.isfinite(tension) else "tension must be positive"
    assert detail.at[0, "force_projection_reason"] == ""
    assert detail.at[1, "force_projection_reason"] == reason
    messages = [record.message for record in caplog.records if record.levelname == "WARNING"]
    assert len(messages) == 1
    assert "invalid-line" in messages[0]
    assert str(tension) in messages[0]
    assert reason in messages[0]


@pytest.mark.parametrize("vertical", [{}, {"end_Gz_force": 0.0}])
def test_float32_one_unit_excess_beyond_storage_spacing_is_flagged(line_stiffness, vertical):
    # Review of e8b0401f (P3): float32 2000.0010 is stored as 2000.0009765625;
    # its half-spacing (2**-14) cannot bring it to the 2000.0008 kN tension.
    frame = pd.DataFrame([line(np.float32(2000.0010), 0.0, 2000.0008,
                               force_rounding_decimals=4, **vertical)])
    assert_flagged_with_unknown_totals(line_stiffness(frame))


def test_float32_measured_vertical_beyond_storage_spacing_is_flagged(line_stiffness):
    frame = pd.DataFrame([line(0.0, 0.0, 2000.0008, end_Gz_force=np.float32(2000.0010),
                               force_rounding_decimals=4)])
    assert_flagged_with_unknown_totals(line_stiffness(frame))


# Float32 storage allowances point components toward zero and tension upward.
@pytest.mark.parametrize("fx,tension", [(1024.0, 1023.9999), (4096.0, 4095.9998)])
def test_float32_component_allowance_points_toward_zero(line_stiffness, fx, tension):
    # At 4096, the half-gap toward zero is about 0.00012, so the lowest
    # four-decimal source is 4095.9999. Using the upper gap instead admits
    # 4095.9998. Keep the earlier 1024 endpoint case as well.
    frame = pd.DataFrame([line(np.float32(fx), 0.0, tension, force_rounding_decimals=4)])
    result = line_stiffness(frame)
    assert result["stiffness_df"].at[0, "inconsistent_force_projection"]
    assert pd.isna(result["summary"]["K_xx_total"])


def test_float32_tension_allowance_points_toward_infinity(line_stiffness):
    # float32(4096.0002) is stored as 4096.0. Its upper gap is 2**-11, so
    # toward +inf the tension can rise by 2**-12 to 4096.000244, which rounds
    # to 4096.0002 and admits Fx 4096.0002. Toward 0 the lower gap is 2**-12,
    # the rise only 2**-13 to 4096.000122 (4096.0001), and the line would be
    # flagged.
    frame = pd.DataFrame([line(4096.0002, 0.0, np.float32(4096.0002), force_rounding_decimals=4)])
    assert float(frame.at[0, "current_tension"]) == 4096.0
    result = line_stiffness(frame)
    assert not result["stiffness_df"].at[0, "inconsistent_force_projection"]
    # K_xx = EA / L x (Fx / T)^2 = 100 x (4096.0002 / 4096)^2, about 100 kN/m.
    assert result["summary"]["K_xx_total"] == pytest.approx(100 * (4096.0002 / 4096.0) ** 2, rel=1e-9)


def test_float16_max_tension_keeps_finite_storage_allowance(line_stiffness):
    # Review of 20147d2c (#4509, Codex): float16 65504 is the largest finite
    # value; its upper neighbour is inf, which made the tension allowance
    # infinite and passed Fx 65600 kN, a 96 kN excess. Four decimals.
    frame = pd.DataFrame([line(65600.0, 0.0, np.float16(65504), end_Gz_force=0.0,
                               force_rounding_decimals=4)])
    assert_flagged_with_unknown_totals(line_stiffness(frame))


@pytest.mark.parametrize("vertical", [{}, {"end_Gz_force": 0.0}])
@pytest.mark.parametrize("fx", [65519.0, 65519.9999, 65520.0])
def test_float16_overflow_midpoint_is_excluded(line_stiffness, vertical, fx):
    frame = pd.DataFrame([line(fx, 0.0, np.float16(65504),
                               force_rounding_decimals=4, **vertical)])
    result = line_stiffness(frame)
    if fx >= 65520.0:
        assert_flagged_with_unknown_totals(result)
    else:
        assert not result["stiffness_df"].at[0, "inconsistent_force_projection"]
        assert np.isfinite(result["summary"]["K_xx_total"])


@pytest.mark.parametrize("fx,tension", [(2000.0010, 2000.0009), (2048.0, 2047.9999)])
@pytest.mark.parametrize("vertical", [{}, {"end_Gz_force": 0.0}])
def test_storage_interval_cannot_hide_one_decimal_unit(line_stiffness, fx, tension, vertical):
    frame = pd.DataFrame([line(np.float32(fx), 0.0, tension,
                               force_rounding_decimals=4, **vertical)])
    assert_flagged_with_unknown_totals(line_stiffness(frame))


@pytest.mark.parametrize("component,value", [
    (component, value)
    for component in ("end_Gx_force", "end_Gy_force", "end_Gz_force")
    for value in (np.nan, np.inf, -np.inf)
    if component != "end_Gz_force" or not np.isnan(value)
])
def test_nonfinite_force_components_are_flagged(line_stiffness, component, value):
    row = line(3.0, 0.0, 5.0, end_Gz_force=-4.0)
    row[component] = value
    result = line_stiffness(pd.DataFrame([row]))
    assert_flagged_with_unknown_totals(result)
    assert "not finite" in result["stiffness_df"].at[0, "force_projection_reason"]


def test_low_precision_zero_does_not_widen_other_operands(line_stiffness):
    frame = pd.DataFrame([line(999.0, np.float16(0), 1000.0)])
    result = line_stiffness(frame)
    assert not result["stiffness_df"].at[0, "inconsistent_force_projection"]
    assert result["summary"]["K_zz_total"] == pytest.approx(0.1999)
    assert np.isfinite(result["summary"]["T_heave"])


@pytest.mark.parametrize("tension,invalid", [(5.0, False), (0.0, True), ("5.0", False)])
def test_object_force_columns_are_numeric(line_stiffness, tension, invalid):
    frame = pd.DataFrame([line(3.0, 0.0, tension, end_Gz_force=-4.0)], dtype=object)
    result = line_stiffness(frame)
    if invalid:
        assert_flagged_with_unknown_totals(result)
    else:
        assert result["summary"]["K_xx_total"] == pytest.approx(36.0)
        assert result["summary"]["K_zz_total"] == pytest.approx(64.0)


@pytest.mark.parametrize("column", ["line_EA", "line_length", "fender_properties"])
def test_csv_expressions_are_rejected(mooring, monkeypatch, tmp_path, column):
    namespace = type(mooring).get_target_pretension.__globals__
    monkeypatch.setitem(namespace, "is_file_valid_func", lambda name, root: (True, name))
    cfg = {"Analysis": {"analysis_root_folder": str(tmp_path)}}
    values = {"line_length": ["[100.0]"], "line_EA": ["[10000.0]"]}
    values[column] = ["len('abc')"]
    path = tmp_path / "values.csv"
    pd.DataFrame(values).to_csv(path, index=False)
    kind = "target_fender_force" if column == "fender_properties" else "target_pretension"
    loader = mooring.get_target_fender_force if column == "fender_properties" else mooring.get_target_pretension
    with pytest.raises(ValueError):
        loader(cfg, {kind: {"filename": str(path)}})


@pytest.mark.parametrize("column", ["line_EA", "line_length"])
def test_stiffness_expressions_are_rejected(line_stiffness, column):
    row = line(3.0, 0.0, 5.0, end_Gz_force=-4.0)
    row[column] = "len('abc')"
    with pytest.raises(ValueError):
        line_stiffness(pd.DataFrame([row]))


def test_csv_literal_lists_are_preserved(mooring, monkeypatch, tmp_path):
    namespace = type(mooring).get_target_pretension.__globals__
    monkeypatch.setitem(namespace, "is_file_valid_func", lambda name, root: (True, name))
    cfg = {"Analysis": {"analysis_root_folder": str(tmp_path)}}
    path = tmp_path / "values.csv"
    pd.DataFrame({"line_length": ["[100.0, 50.0]"], "line_EA": ["[10000.0, None]"]}).to_csv(
        path, index=False)
    result = mooring.get_target_pretension(cfg, {"target_pretension": {"filename": str(path)}})
    assert result.at[0, "line_length"] == [100.0, 50.0]
    assert result.at[0, "line_EA"] == [10000.0, None]
    pd.DataFrame({"fender_properties": ["{'stiffness': 100.0}"]}).to_csv(path, index=False)
    result = mooring.get_target_fender_force(cfg, {"target_fender_force": {"filename": str(path)}})
    assert result.at[0, "fender_properties"] == {"stiffness": 100.0}
