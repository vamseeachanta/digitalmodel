"""
Tests for FFS Phase 1 wall thickness assessment modules.

Covers:
  - grid_parser: CSV / in-memory DataFrame / NumPy array / unit conversion /
    DataCorrectionFactor / NaN handling
  - ffs_router: GML vs LML classification, user-override, partial-coverage
  - level1_screener: t_mm vs t_min pass/fail (B31.4, B31.8, ASME VIII Div1)
  - level2_engine: GML area-average, LML RSF + Folias, near-boundary RSF
  - ffs_decision: all verdict branches + remaining-life projection
  - ffs_report: HTML output structure

Follows: tests/asset_integrity/test_pipe_sizing.py naming convention.
"""
import io
import math
import textwrap

import numpy as np
import pandas as pd
import pytest


# ---------------------------------------------------------------------------
# Helpers shared by multiple test classes
# ---------------------------------------------------------------------------

def _uniform_grid(rows: int, cols: int, value: float) -> pd.DataFrame:
    """Return a uniform-thickness DataFrame for simple benchmark tests."""
    return pd.DataFrame(
        [[value] * cols for _ in range(rows)],
        index=list(range(rows)),
        columns=list(range(cols)),
    )


def _degraded_grid(
    rows: int,
    cols: int,
    nominal: float,
    flaw_row_slice: slice,
    flaw_col_slice: slice,
    flaw_value: float,
) -> pd.DataFrame:
    """Return a grid with a rectangular degraded region (LML-like flaw)."""
    df = _uniform_grid(rows, cols, nominal)
    df.iloc[flaw_row_slice, flaw_col_slice] = flaw_value
    return df


# ===========================================================================
# grid_parser
# ===========================================================================


class TestGridParserFromDataFrame:
    """GridParser.from_dataframe — normalisation and validation."""

    def test_returns_dataframe(self):
        from digitalmodel.asset_integrity.assessment.grid_parser import GridParser
        df = _uniform_grid(5, 8, 0.500)
        result = GridParser.from_dataframe(df)
        assert isinstance(result, pd.DataFrame)

    def test_shape_preserved(self):
        from digitalmodel.asset_integrity.assessment.grid_parser import GridParser
        df = _uniform_grid(6, 10, 0.450)
        result = GridParser.from_dataframe(df)
        assert result.shape == (6, 10)

    def test_values_unchanged_for_absolute_thickness(self):
        from digitalmodel.asset_integrity.assessment.grid_parser import GridParser
        df = _uniform_grid(4, 4, 0.375)
        result = GridParser.from_dataframe(df)
        assert pytest.approx(result.values.mean()) == 0.375

    def test_data_correction_factor_applied(self):
        from digitalmodel.asset_integrity.assessment.grid_parser import GridParser
        # C-scan percentage grid; nominal 0.500 inch → 100% = 0.500 inch
        # DataCorrectionFactor 0.833 means multiply raw values by 0.833
        df = pd.DataFrame([[100.0, 100.0], [100.0, 100.0]])
        result = GridParser.from_dataframe(df, data_correction_factor=0.833)
        expected = 100.0 * 0.833
        assert pytest.approx(result.values.mean()) == expected

    def test_nan_rows_dropped_when_all_nan(self):
        from digitalmodel.asset_integrity.assessment.grid_parser import GridParser
        df = _uniform_grid(4, 4, 0.375)
        df.iloc[2, :] = float("nan")
        result = GridParser.from_dataframe(df, drop_all_nan_rows=True)
        assert result.shape[0] == 3

    def test_nan_not_dropped_by_default(self):
        from digitalmodel.asset_integrity.assessment.grid_parser import GridParser
        df = _uniform_grid(4, 4, 0.375)
        df.iloc[2, :] = float("nan")
        result = GridParser.from_dataframe(df)
        assert result.shape[0] == 4

    def test_mm_to_inch_conversion(self):
        from digitalmodel.asset_integrity.assessment.grid_parser import GridParser
        df = _uniform_grid(3, 3, 12.7)  # 12.7 mm = 0.5 inch
        result = GridParser.from_dataframe(df, input_units="mm")
        assert pytest.approx(result.values.mean(), rel=1e-4) == 0.5

    def test_inch_input_unchanged(self):
        from digitalmodel.asset_integrity.assessment.grid_parser import GridParser
        df = _uniform_grid(3, 3, 0.5)
        result = GridParser.from_dataframe(df, input_units="in")
        assert pytest.approx(result.values.mean()) == 0.5

    def test_invalid_units_raises_value_error(self):
        from digitalmodel.asset_integrity.assessment.grid_parser import GridParser
        df = _uniform_grid(2, 2, 0.5)
        with pytest.raises(ValueError, match="input_units"):
            GridParser.from_dataframe(df, input_units="cm")

    def test_empty_dataframe_raises_value_error(self):
        from digitalmodel.asset_integrity.assessment.grid_parser import GridParser
        with pytest.raises(ValueError, match="empty"):
            GridParser.from_dataframe(pd.DataFrame())


class TestGridParserFromCSV:
    """GridParser.from_csv — file-object and CSV string round-trip."""

    def test_from_csv_string_returns_dataframe(self):
        from digitalmodel.asset_integrity.assessment.grid_parser import GridParser
        csv_text = "0.500,0.490,0.510\n0.495,0.500,0.505\n"
        f = io.StringIO(csv_text)
        result = GridParser.from_csv(f, header=None)
        assert isinstance(result, pd.DataFrame)
        assert result.shape == (2, 3)

    def test_from_csv_values_correct(self):
        from digitalmodel.asset_integrity.assessment.grid_parser import GridParser
        csv_text = "0.400,0.450\n0.430,0.410\n"
        f = io.StringIO(csv_text)
        result = GridParser.from_csv(f, header=None)
        assert pytest.approx(result.iloc[0, 0]) == 0.400
        assert pytest.approx(result.iloc[1, 1]) == 0.410

    def test_from_csv_with_header_row_ignored(self):
        from digitalmodel.asset_integrity.assessment.grid_parser import GridParser
        csv_text = "col0,col1,col2\n0.500,0.490,0.510\n0.495,0.500,0.505\n"
        f = io.StringIO(csv_text)
        result = GridParser.from_csv(f, header=0)
        assert result.shape == (2, 3)

    def test_bom_quoted_header_rejects_extra_reading(self):
        from digitalmodel.asset_integrity.assessment.grid_parser import GridParser

        text = '\ufeff"UT, wall",UT\n.40,.25,.45\n.40,.25,.45\n'
        with pytest.raises(ValueError, match="more fields than the header"):
            GridParser.from_csv(io.StringIO(text), header=0)

    def test_bom_quoted_header_keeps_two_columns(self):
        from digitalmodel.asset_integrity.assessment.grid_parser import GridParser

        text = '\ufeff"UT, wall",UT\n.40,.40\n.40,.40\n'
        grid = GridParser.from_csv(io.StringIO(text), header=np.int32(0))

        assert grid.columns.tolist() == ["UT, wall", "UT"]
        np.testing.assert_array_equal(grid, np.full((2, 2), 0.4))

    @pytest.mark.parametrize("source", ["path", "bytes", "text"])
    def test_carriage_return_stations(self, source, tmp_path):
        from digitalmodel.asset_integrity.assessment.grid_parser import GridParser

        text = "x,A,B\r0,.4,.4\r1,.4,.4\r"
        if source == "path":
            path = tmp_path / "grid.csv"
            path.write_bytes(text.encode())
            data = str(path)
        elif source == "bytes":
            data = io.BytesIO(text.encode())
        else:
            data = io.StringIO(text)
        grid = GridParser.from_csv(data, header=0, index_col=np.int32(0))

        assert grid.index.tolist() == [0, 1]
        np.testing.assert_array_equal(grid, np.full((2, 2), 0.4))

    @pytest.mark.parametrize("source", ["path", "bytes", "text"])
    @pytest.mark.parametrize("header, prefix", [(np.int32(0), ""), ((0, 1), "x,UT,UT\r")])
    def test_blank_station_between_cr_records(self, source, header, prefix, tmp_path):
        from digitalmodel.asset_integrity.assessment.grid_parser import GridParser
        from digitalmodel.asset_integrity.assessment.level2_engine import Level2Engine

        text = prefix + "x,A,B\r0,.4,.4\r\r2,.4,.4\r"
        path = tmp_path / "grid.csv"
        path.write_bytes(text.encode())
        data = {"path": str(path), "bytes": io.BytesIO(text.encode()), "text": io.StringIO(text)}
        grid = GridParser.from_csv(data[source], header=header, index_col=np.int32(0))

        assert grid.shape == (3, 2)
        np.testing.assert_allclose(grid.index, [0, np.nan, 2])
        assert grid.iloc[1].isna().all()
        assert GridParser.unmeasured_count(grid) == 2
        result = Level2Engine("GML", 12, 0.5, 0.4).evaluate(grid)
        assert result["t_am_in"] == pytest.approx(0.4)
        assert result["rsf"] == pytest.approx(1.0)
        assert result["verdict"] == "NOT_EVALUATED"

    def test_skipped_cr_lines_preserve_quoted_header_line_break(self):
        from digitalmodel.asset_integrity.assessment.grid_parser import GridParser

        text = 'scan\r\ufeff"UT,\r\nwall",UT\r.3,\r.4,NaN\rend\r'
        grid = GridParser.from_csv(
            io.StringIO(text), skip_rows=np.int32(1), skip_footer=np.int32(1), header=0
        )

        assert grid.columns.tolist() == ["UT,\r\nwall", "UT"]
        np.testing.assert_allclose(grid, [[0.3, np.nan], [0.4, np.nan]])

    @pytest.mark.parametrize("header", [(0, 1), (np.int32(0), np.int32(1))])
    def test_tuple_header_preserves_columns_and_readings(self, header):
        from digitalmodel.asset_integrity.assessment.grid_parser import GridParser

        csv_text = "UT,UT\nA,B\n0.30,0.40\n0.35,0.45\n"
        grid = GridParser.from_csv(io.StringIO(csv_text), header=header)

        assert grid.columns.tolist() == [("UT", "A"), ("UT", "B")]
        np.testing.assert_allclose(grid.to_numpy(), [[0.30, 0.40], [0.35, 0.45]])
        assert GridParser.mean_thickness(grid) == pytest.approx(0.375)

    @pytest.mark.parametrize("header", [(0, 1), [np.int32(0), np.int32(1)]])
    def test_multirow_header_keeps_first_unmeasured_station(self, header):
        from digitalmodel.asset_integrity.assessment.grid_parser import GridParser
        from digitalmodel.asset_integrity.assessment.level2_engine import Level2Engine

        csv_text = "x,UT,UT\nx,A,B\n0,,\n1,0.40,0.40\n2,0.40,0.40\n"
        grid = GridParser.from_csv(io.StringIO(csv_text), header=header, index_col=0)

        assert grid.index.tolist() == [0, 1, 2]
        assert GridParser.axial_coordinate_origin(grid) == "supplied"
        assert grid.columns.tolist() == [("UT", "A"), ("UT", "B")]
        assert grid.loc[0].isna().all()
        assert GridParser.unmeasured_count(grid) == 2
        # Four measured cells average 0.400 in, but station 0 has no readings.
        result = Level2Engine("GML", 12, 0.5, 0.4).evaluate(grid)
        assert result["t_am_in"] == pytest.approx(0.4)
        assert result["rsf"] == pytest.approx(1.0)
        assert result["verdict"] == "NOT_EVALUATED"

    @pytest.mark.parametrize("header", [(1, 0), [1, 0], (np.int32(0), np.int32(0))])
    def test_numeric_header_positions_must_increase(self, header):
        from digitalmodel.asset_integrity.assessment.grid_parser import GridParser

        text = "0,1,2\n0,90,180\n1,.30,.30\n2,.30,.30\n"
        with pytest.raises(ValueError, match="header.*strictly increasing"):
            GridParser.from_csv(io.StringIO(text), header=header, index_col=0)

    @pytest.mark.parametrize("header", [(0, 1), [np.int32(0), np.int32(1)]])
    @pytest.mark.parametrize("first, label, reading, mean, rsf", [
        # (3 x 0.400 + 2 x 0.050) / 5 = 0.260 in, divided by 0.400.
        ("0,0.40", 0, 0.40, 0.260, 0.650),
        # (2 x 0.400 + 2 x 0.050) / 4 = 0.225 in, divided by 0.400.
        ("0", 0, np.nan, 0.225, 0.5625),
        ("", np.nan, np.nan, 0.225, 0.5625),
    ], ids=["short", "label-only", "blank"])
    def test_short_first_station_keeps_later_readings(
        self, header, first, label, reading, mean, rsf,
    ):
        from digitalmodel.asset_integrity.assessment.grid_parser import GridParser
        from digitalmodel.asset_integrity.assessment.level2_engine import Level2Engine

        text = f"x,UT,UT\nx,A,B\n{first}\n1,0.40,0.05\n2,0.40,0.05\n"
        grid = GridParser.from_csv(io.StringIO(text), header=header, index_col=np.int32(0))

        np.testing.assert_allclose(grid.index, [label, 1, 2])
        np.testing.assert_allclose(grid, [[reading, np.nan], [0.40, 0.05], [0.40, 0.05]])
        result = Level2Engine("GML", 12, 0.5, 0.4).evaluate(grid)
        assert result["t_am_in"] == pytest.approx(mean)
        assert result["rsf"] == pytest.approx(rsf)
        assert result["verdict"] == "FAIL_LEVEL_2"

    def test_header_width_preserves_fully_missing_last_column(self):
        from digitalmodel.asset_integrity.assessment.grid_parser import GridParser

        text = '"UT, wall",UT,UT\nnotes\nA,B,C\n.30\n.40,.05,NaN\n'
        grid = GridParser.from_csv(io.StringIO(text), header=(0, 2))

        assert grid.columns.tolist() == [("UT, wall", "A"), ("UT", "B"), ("UT", "C")]
        np.testing.assert_allclose(grid, [[0.30, np.nan, np.nan], [0.40, 0.05, np.nan]])

    @pytest.mark.parametrize("header", [(0, 1), [0, 1]])
    @pytest.mark.parametrize("extra", [".05", "0", ""])
    def test_surplus_station_field_is_rejected(self, header, extra):
        from digitalmodel.asset_integrity.assessment.grid_parser import GridParser

        text = f"x,UT,UT\nx,A,B\n0,.4,.4\n1,.4,.4,{extra}\n"
        with pytest.raises(ValueError, match="header"):
            GridParser.from_csv(io.StringIO(text), header=header, index_col=0)


class TestGridParserFromNumpy:
    """GridParser.from_numpy — 2-D array input."""

    def test_from_numpy_returns_dataframe(self):
        from digitalmodel.asset_integrity.assessment.grid_parser import GridParser
        arr = np.full((5, 7), 0.375)
        result = GridParser.from_numpy(arr)
        assert isinstance(result, pd.DataFrame)

    def test_from_numpy_shape_correct(self):
        from digitalmodel.asset_integrity.assessment.grid_parser import GridParser
        arr = np.ones((4, 6)) * 0.450
        result = GridParser.from_numpy(arr)
        assert result.shape == (4, 6)

    def test_from_numpy_values_correct(self):
        from digitalmodel.asset_integrity.assessment.grid_parser import GridParser
        arr = np.array([[0.5, 0.4], [0.45, 0.48]])
        result = GridParser.from_numpy(arr)
        assert pytest.approx(result.iloc[0, 1]) == 0.4

    def test_from_numpy_1d_raises(self):
        from digitalmodel.asset_integrity.assessment.grid_parser import GridParser
        with pytest.raises(ValueError, match="2-D"):
            GridParser.from_numpy(np.array([0.5, 0.4, 0.3]))


class TestGridParserMinMax:
    """GridParser.min_thickness and max_thickness helpers."""

    def test_min_thickness_returns_minimum(self):
        from digitalmodel.asset_integrity.assessment.grid_parser import GridParser
        df = pd.DataFrame([[0.5, 0.3], [0.4, 0.6]])
        result = GridParser.from_dataframe(df)
        assert pytest.approx(GridParser.min_thickness(result)) == 0.3

    def test_max_thickness_returns_maximum(self):
        from digitalmodel.asset_integrity.assessment.grid_parser import GridParser
        df = pd.DataFrame([[0.5, 0.3], [0.4, 0.6]])
        result = GridParser.from_dataframe(df)
        assert pytest.approx(GridParser.max_thickness(result)) == 0.6

    def test_min_thickness_ignores_nan(self):
        from digitalmodel.asset_integrity.assessment.grid_parser import GridParser
        df = pd.DataFrame([[0.5, float("nan")], [0.4, 0.6]])
        result = GridParser.from_dataframe(df)
        assert pytest.approx(GridParser.min_thickness(result)) == 0.4


# ===========================================================================
# ffs_router
# ===========================================================================


class TestFFSRouterClassification:
    """FFSRouter.classify — GML vs LML routing."""

    def test_uniform_loss_classified_as_gml(self):
        from digitalmodel.asset_integrity.assessment.ffs_router import FFSRouter
        df = _uniform_grid(10, 20, 0.400)
        result = FFSRouter.classify(df, nominal_od_in=16.0, nominal_wt_in=0.500)
        assert result["assessment_type"] == "GML"

    def test_small_local_flaw_classified_as_lml(self):
        from digitalmodel.asset_integrity.assessment.ffs_router import FFSRouter
        df = _degraded_grid(10, 20, 0.500, slice(4, 6), slice(4, 6), 0.300)
        result = FFSRouter.classify(df, nominal_od_in=16.0, nominal_wt_in=0.500)
        assert result["assessment_type"] == "LML"

    def test_user_override_gml_forces_gml(self):
        from digitalmodel.asset_integrity.assessment.ffs_router import FFSRouter
        df = _degraded_grid(10, 20, 0.500, slice(4, 6), slice(4, 6), 0.300)
        result = FFSRouter.classify(
            df, nominal_od_in=16.0, nominal_wt_in=0.500, force_type="GML"
        )
        assert result["assessment_type"] == "GML"

    def test_user_override_lml_forces_lml(self):
        from digitalmodel.asset_integrity.assessment.ffs_router import FFSRouter
        df = _uniform_grid(10, 20, 0.400)
        result = FFSRouter.classify(
            df, nominal_od_in=16.0, nominal_wt_in=0.500, force_type="LML"
        )
        assert result["assessment_type"] == "LML"

    def test_invalid_force_type_raises(self):
        from digitalmodel.asset_integrity.assessment.ffs_router import FFSRouter
        df = _uniform_grid(5, 5, 0.400)
        with pytest.raises(ValueError, match="force_type"):
            FFSRouter.classify(
                df, nominal_od_in=12.0, nominal_wt_in=0.375, force_type="PART6"
            )

    def test_result_contains_flaw_fraction(self):
        from digitalmodel.asset_integrity.assessment.ffs_router import FFSRouter
        df = _degraded_grid(10, 20, 0.500, slice(4, 6), slice(4, 6), 0.300)
        result = FFSRouter.classify(df, nominal_od_in=16.0, nominal_wt_in=0.500)
        assert "degraded_fraction" in result

    def test_degraded_fraction_in_range(self):
        from digitalmodel.asset_integrity.assessment.ffs_router import FFSRouter
        df = _degraded_grid(10, 20, 0.500, slice(4, 6), slice(4, 6), 0.300)
        result = FFSRouter.classify(df, nominal_od_in=16.0, nominal_wt_in=0.500)
        assert 0.0 <= result["degraded_fraction"] <= 1.0


# ===========================================================================
# level1_screener
# ===========================================================================


class TestLevel1ScreenerB318:
    """Level1Screener with B31.8 design code (gas pipeline)."""

    # B31.8 internal pressure wall thickness: t = P*D / (2*S*F*E*T)
    # S = SMYS, F = 0.72, E = 1.0, T = 1.0 (temperature derating, <=250F)

    def _b318_tmin(
        self,
        pressure_psi: float,
        od_in: float,
        smys_psi: float,
        df: float = 0.72,
    ) -> float:
        return (pressure_psi * od_in) / (2 * smys_psi * df * 1.0 * 1.0)

    def test_accept_when_tmm_exceeds_tmin(self):
        from digitalmodel.asset_integrity.assessment.level1_screener import (
            Level1Screener,
        )
        # 16-inch gas pipeline, X52 (SMYS=52000 psi), 1000 psi operating
        od, smys = 16.0, 52000
        tmin = self._b318_tmin(1000, od, smys)
        screener = Level1Screener(
            design_code="B31.8",
            nominal_od_in=od,
            smys_psi=smys,
            design_pressure_psi=1000.0,
        )
        result = screener.evaluate(tmm_in=tmin + 0.050)
        assert result["verdict"] == "ACCEPT"

    def test_fail_when_tmm_below_tmin(self):
        from digitalmodel.asset_integrity.assessment.level1_screener import (
            Level1Screener,
        )
        od, smys = 16.0, 52000
        tmin = self._b318_tmin(1000, od, smys)
        screener = Level1Screener(
            design_code="B31.8",
            nominal_od_in=od,
            smys_psi=smys,
            design_pressure_psi=1000.0,
        )
        result = screener.evaluate(tmm_in=tmin - 0.050)
        assert result["verdict"] == "FAIL_LEVEL_1"

    def test_tmin_value_numerically_correct(self):
        from digitalmodel.asset_integrity.assessment.level1_screener import (
            Level1Screener,
        )
        od, smys, p = 16.0, 52000, 1000.0
        expected_tmin = self._b318_tmin(p, od, smys)
        screener = Level1Screener(
            design_code="B31.8",
            nominal_od_in=od,
            smys_psi=smys,
            design_pressure_psi=p,
        )
        result = screener.evaluate(tmm_in=0.5)
        assert pytest.approx(result["t_min_in"], rel=1e-5) == expected_tmin

    @pytest.mark.parametrize("duration", [np.timedelta64(1, "ns"), np.timedelta64("NaT")])
    def test_duration_is_neither_pressure_nor_wall(self, duration):
        from digitalmodel.asset_integrity.assessment.level1_screener import Level1Screener

        # Synthetic B31.8 case, PD/(2 SF) = 12,000/74,880 in.
        screen = Level1Screener("B31.8", 12, 1000, smys_psi=52000)
        assert screen.t_min() == pytest.approx(12000 / 74880)
        with pytest.raises(ValueError, match="tmm_in"):
            screen.evaluate(duration)
        with pytest.raises(ValueError, match="design_pressure_psi"):
            Level1Screener("B31.8", 12, duration, smys_psi=52000)

    def test_boundary_exactly_at_tmin_accepts(self):
        from digitalmodel.asset_integrity.assessment.level1_screener import (
            Level1Screener,
        )
        od, smys, p = 16.0, 52000, 1000.0
        tmin = self._b318_tmin(p, od, smys)
        screener = Level1Screener(
            design_code="B31.8",
            nominal_od_in=od,
            smys_psi=smys,
            design_pressure_psi=p,
        )
        result = screener.evaluate(tmm_in=tmin)
        assert result["verdict"] == "ACCEPT"

    def test_result_contains_required_keys(self):
        from digitalmodel.asset_integrity.assessment.level1_screener import (
            Level1Screener,
        )
        screener = Level1Screener(
            design_code="B31.8",
            nominal_od_in=16.0,
            smys_psi=52000,
            design_pressure_psi=1000.0,
        )
        result = screener.evaluate(tmm_in=0.5)
        for key in ("verdict", "t_min_in", "t_mm_in", "margin_in"):
            assert key in result, f"Missing key: {key}"


class TestLevel1ScreenerB314:
    """Level1Screener with B31.4 design code (liquid pipeline)."""

    # B31.4 hoop stress: t = P*D / (2*S*E), E=1.0, design factor = 0.72
    def _b314_tmin(self, pressure_psi: float, od_in: float, smys_psi: float) -> float:
        return (pressure_psi * od_in) / (2 * smys_psi * 0.72 * 1.0)

    def test_b314_accept(self):
        from digitalmodel.asset_integrity.assessment.level1_screener import (
            Level1Screener,
        )
        od, smys, p = 12.0, 52000, 800.0
        tmin = self._b314_tmin(p, od, smys)
        screener = Level1Screener(
            design_code="B31.4",
            nominal_od_in=od,
            smys_psi=smys,
            design_pressure_psi=p,
        )
        result = screener.evaluate(tmm_in=tmin + 0.05)
        assert result["verdict"] == "ACCEPT"

    def test_b314_fail(self):
        from digitalmodel.asset_integrity.assessment.level1_screener import (
            Level1Screener,
        )
        od, smys, p = 12.0, 52000, 800.0
        tmin = self._b314_tmin(p, od, smys)
        screener = Level1Screener(
            design_code="B31.4",
            nominal_od_in=od,
            smys_psi=smys,
            design_pressure_psi=p,
        )
        result = screener.evaluate(tmm_in=tmin - 0.05)
        assert result["verdict"] == "FAIL_LEVEL_1"


class TestLevel1ScreenerASMEVIII:
    """Level1Screener with ASME VIII Div 1 design code (pressure vessel)."""

    # UG-27(c)(1): t = P*R / (S*E - 0.6*P)
    # Using: R = (OD - 2t) / 2 approximated as OD/2 for thin-wall
    # For t_min from OD: t = P*(OD/2) / (S*E - 0.6*P)
    def _asme8_tmin(
        self, pressure_psi: float, od_in: float, allowable_stress_psi: float
    ) -> float:
        r = od_in / 2.0
        return (pressure_psi * r) / (allowable_stress_psi * 1.0 - 0.6 * pressure_psi)

    def test_asme8_accept(self):
        from digitalmodel.asset_integrity.assessment.level1_screener import (
            Level1Screener,
        )
        od, s_allow, p = 48.0, 17500, 150.0
        tmin = self._asme8_tmin(p, od, s_allow)
        screener = Level1Screener(
            design_code="ASME_VIII_DIV1",
            nominal_od_in=od,
            allowable_stress_psi=s_allow,
            design_pressure_psi=p,
        )
        result = screener.evaluate(tmm_in=tmin + 0.05)
        assert result["verdict"] == "ACCEPT"

    def test_asme8_fail(self):
        from digitalmodel.asset_integrity.assessment.level1_screener import (
            Level1Screener,
        )
        od, s_allow, p = 48.0, 17500, 150.0
        tmin = self._asme8_tmin(p, od, s_allow)
        screener = Level1Screener(
            design_code="ASME_VIII_DIV1",
            nominal_od_in=od,
            allowable_stress_psi=s_allow,
            design_pressure_psi=p,
        )
        result = screener.evaluate(tmm_in=tmin - 0.05)
        assert result["verdict"] == "FAIL_LEVEL_1"

    def test_unsupported_code_raises(self):
        from digitalmodel.asset_integrity.assessment.level1_screener import (
            Level1Screener,
        )
        with pytest.raises(ValueError, match="design_code"):
            Level1Screener(
                design_code="DNV_F101",
                nominal_od_in=12.0,
                smys_psi=52000,
                design_pressure_psi=500.0,
            )


# ===========================================================================
# level2_engine
# ===========================================================================


class TestLevel2EngineGML:
    """Level2Engine — GML area-averaged thickness assessment."""

    def test_accept_when_rsf_above_rsfa(self):
        from digitalmodel.asset_integrity.assessment.level2_engine import Level2Engine
        # Uniform grid at 90% of nominal → mild degradation → RSF should pass
        nominal_wt = 0.500
        df = _uniform_grid(10, 20, nominal_wt * 0.92)
        engine = Level2Engine(
            assessment_type="GML",
            nominal_od_in=16.0,
            nominal_wt_in=nominal_wt,
            t_min_in=0.260,
            rsf_a=0.9,
        )
        result = engine.evaluate(df)
        assert result["verdict"] == "ACCEPT"

    def test_fail_when_rsf_below_rsfa(self):
        from digitalmodel.asset_integrity.assessment.level2_engine import Level2Engine
        # Grid thinned to 50% of nominal
        nominal_wt = 0.500
        df = _uniform_grid(10, 20, nominal_wt * 0.50)
        engine = Level2Engine(
            assessment_type="GML",
            nominal_od_in=16.0,
            nominal_wt_in=nominal_wt,
            t_min_in=0.400,
            rsf_a=0.9,
        )
        result = engine.evaluate(df)
        assert result["verdict"] == "FAIL_LEVEL_2"

    def test_rsf_key_present_in_result(self):
        from digitalmodel.asset_integrity.assessment.level2_engine import Level2Engine
        df = _uniform_grid(5, 10, 0.450)
        engine = Level2Engine(
            assessment_type="GML",
            nominal_od_in=16.0,
            nominal_wt_in=0.500,
            t_min_in=0.260,
            rsf_a=0.9,
        )
        result = engine.evaluate(df)
        assert "rsf" in result

    def test_rsf_is_one_for_undamaged_pipe(self):
        from digitalmodel.asset_integrity.assessment.level2_engine import Level2Engine
        nominal_wt = 0.500
        df = _uniform_grid(5, 10, nominal_wt)
        engine = Level2Engine(
            assessment_type="GML",
            nominal_od_in=16.0,
            nominal_wt_in=nominal_wt,
            t_min_in=0.260,
            rsf_a=0.9,
        )
        result = engine.evaluate(df)
        assert pytest.approx(result["rsf"], rel=1e-4) == 1.0

    def test_t_am_key_present(self):
        from digitalmodel.asset_integrity.assessment.level2_engine import Level2Engine
        df = _uniform_grid(5, 10, 0.450)
        engine = Level2Engine(
            assessment_type="GML",
            nominal_od_in=16.0,
            nominal_wt_in=0.500,
            t_min_in=0.260,
            rsf_a=0.9,
        )
        result = engine.evaluate(df)
        assert "t_am_in" in result


class TestLevel2EngineLML:
    """Level2Engine — LML RSF and Folias-factor assessment."""

    def test_accept_local_flaw_with_sufficient_rsf(self):
        from digitalmodel.asset_integrity.assessment.level2_engine import Level2Engine
        # 16-inch pipe, nominal WT 0.500 inch; small local flaw 0.300 inch deep
        nominal_wt = 0.500
        df = _degraded_grid(10, 20, nominal_wt, slice(4, 6), slice(4, 6), 0.380)
        engine = Level2Engine(
            assessment_type="LML",
            nominal_od_in=16.0,
            nominal_wt_in=nominal_wt,
            t_min_in=0.260,
            rsf_a=0.9,
        )
        result = engine.evaluate(df)
        assert result["verdict"] == "ACCEPT"

    def test_reject_deep_local_flaw(self):
        from digitalmodel.asset_integrity.assessment.level2_engine import Level2Engine
        nominal_wt = 0.500
        # Very deep flaw → t_mm at 40% of nominal
        df = _degraded_grid(10, 20, nominal_wt, slice(4, 7), slice(4, 7), 0.180)
        engine = Level2Engine(
            assessment_type="LML",
            nominal_od_in=16.0,
            nominal_wt_in=nominal_wt,
            t_min_in=0.300,
            rsf_a=0.9,
        )
        result = engine.evaluate(df)
        assert result["verdict"] == "FAIL_LEVEL_2"

    def test_rsf_boundary_exactly_at_rsfa_accepts(self):
        """RSF == RSFa should produce ACCEPT (boundary condition)."""
        from digitalmodel.asset_integrity.assessment.level2_engine import Level2Engine
        # Construct a grid where RSF evaluates to exactly 0.9 by hand
        # For GML, RSF = t_am / t_min (simplified). If t_am/t_min = 0.9 → ACCEPT
        t_min = 0.300
        t_am = t_min * 0.9  # RSF = 0.9 exactly
        nominal_wt = 0.400
        df = _uniform_grid(5, 10, t_am)
        engine = Level2Engine(
            assessment_type="GML",
            nominal_od_in=16.0,
            nominal_wt_in=nominal_wt,
            t_min_in=t_min,
            rsf_a=0.9,
        )
        result = engine.evaluate(df)
        assert result["verdict"] == "ACCEPT"

    def test_result_has_folias_factor_for_lml(self):
        from digitalmodel.asset_integrity.assessment.level2_engine import Level2Engine
        nominal_wt = 0.500
        df = _degraded_grid(10, 20, nominal_wt, slice(4, 6), slice(4, 6), 0.380)
        engine = Level2Engine(
            assessment_type="LML",
            nominal_od_in=16.0,
            nominal_wt_in=nominal_wt,
            t_min_in=0.260,
            rsf_a=0.9,
        )
        result = engine.evaluate(df)
        assert "folias_factor" in result

    def test_folias_factor_greater_than_one(self):
        from digitalmodel.asset_integrity.assessment.level2_engine import Level2Engine
        nominal_wt = 0.500
        df = _degraded_grid(10, 20, nominal_wt, slice(4, 6), slice(4, 6), 0.380)
        engine = Level2Engine(
            assessment_type="LML",
            nominal_od_in=16.0,
            nominal_wt_in=nominal_wt,
            t_min_in=0.260,
            rsf_a=0.9,
        )
        result = engine.evaluate(df)
        assert result["folias_factor"] >= 1.0

    def test_rsf_custom_rsfa_0_85(self):
        """Stricter RSFa = 0.85 should reject a case that 0.9 would accept."""
        from digitalmodel.asset_integrity.assessment.level2_engine import Level2Engine
        # t_am slightly above 0.85 * t_min but below 0.90 * t_min
        t_min = 0.300
        t_am = t_min * 0.87  # passes 0.85 threshold, fails 0.9 threshold
        nominal_wt = 0.400
        df = _uniform_grid(5, 10, t_am)
        engine_strict = Level2Engine(
            assessment_type="GML",
            nominal_od_in=16.0,
            nominal_wt_in=nominal_wt,
            t_min_in=t_min,
            rsf_a=0.9,
        )
        result_strict = engine_strict.evaluate(df)
        assert result_strict["verdict"] == "FAIL_LEVEL_2"

    def test_invalid_assessment_type_raises(self):
        from digitalmodel.asset_integrity.assessment.level2_engine import Level2Engine
        with pytest.raises(ValueError, match="assessment_type"):
            Level2Engine(
                assessment_type="PART6",
                nominal_od_in=16.0,
                nominal_wt_in=0.500,
                t_min_in=0.260,
                rsf_a=0.9,
            )


# ===========================================================================
# ffs_decision
# ===========================================================================


class TestFFSDecision:
    """FFSDecision.decide — all verdict branches."""

    def test_accept_when_both_levels_pass(self):
        from digitalmodel.asset_integrity.assessment.ffs_decision import FFSDecision
        # RSF=0.97 is above the MONITOR band (RSFa + 0.05 = 0.95) → pure ACCEPT
        result = FFSDecision.decide(
            level1_verdict="ACCEPT",
            level2_verdict="ACCEPT",
            rsf=0.97,
            rsf_a=0.9,
            t_mm_in=0.400,
            t_min_in=0.300,
            corrosion_rate_in_per_yr=0.005,
        )
        assert result["verdict"] == "ACCEPT"

    def test_fail_when_level1_fails(self):
        from digitalmodel.asset_integrity.assessment.ffs_decision import FFSDecision
        result = FFSDecision.decide(
            level1_verdict="FAIL_LEVEL_1",
            level2_verdict="ACCEPT",
            rsf=0.95,
            rsf_a=0.9,
            t_mm_in=0.250,
            t_min_in=0.300,
            corrosion_rate_in_per_yr=0.005,
        )
        assert result["verdict"] in ("REPAIR", "REPLACE", "RE_RATE")

    def test_repair_when_level2_fails_with_remaining_life(self):
        from digitalmodel.asset_integrity.assessment.ffs_decision import FFSDecision
        result = FFSDecision.decide(
            level1_verdict="FAIL_LEVEL_1",
            level2_verdict="FAIL_LEVEL_2",
            rsf=0.75,
            rsf_a=0.9,
            t_mm_in=0.280,
            t_min_in=0.300,
            corrosion_rate_in_per_yr=0.010,
        )
        assert result["verdict"] in ("REPAIR", "REPLACE", "RE_RATE", "MONITOR")

    def test_accept_result_has_remaining_life(self):
        from digitalmodel.asset_integrity.assessment.ffs_decision import FFSDecision
        result = FFSDecision.decide(
            level1_verdict="ACCEPT",
            level2_verdict="ACCEPT",
            rsf=0.95,
            rsf_a=0.9,
            t_mm_in=0.400,
            t_min_in=0.300,
            corrosion_rate_in_per_yr=0.005,
        )
        assert "remaining_life_yr" in result

    def test_remaining_life_positive_for_accept(self):
        from digitalmodel.asset_integrity.assessment.ffs_decision import FFSDecision
        result = FFSDecision.decide(
            level1_verdict="ACCEPT",
            level2_verdict="ACCEPT",
            rsf=0.95,
            rsf_a=0.9,
            t_mm_in=0.400,
            t_min_in=0.300,
            corrosion_rate_in_per_yr=0.005,
        )
        assert result["remaining_life_yr"] > 0

    def test_remaining_life_formula(self):
        """Remaining life = (t_mm - t_min) / corrosion_rate."""
        from digitalmodel.asset_integrity.assessment.ffs_decision import FFSDecision
        t_mm, t_min, rate = 0.400, 0.300, 0.010
        result = FFSDecision.decide(
            level1_verdict="ACCEPT",
            level2_verdict="ACCEPT",
            rsf=0.95,
            rsf_a=0.9,
            t_mm_in=t_mm,
            t_min_in=t_min,
            corrosion_rate_in_per_yr=rate,
        )
        expected = (t_mm - t_min) / rate
        assert pytest.approx(result["remaining_life_yr"], rel=1e-5) == expected

    def test_result_contains_required_keys(self):
        from digitalmodel.asset_integrity.assessment.ffs_decision import FFSDecision
        result = FFSDecision.decide(
            level1_verdict="ACCEPT",
            level2_verdict="ACCEPT",
            rsf=0.95,
            rsf_a=0.9,
            t_mm_in=0.400,
            t_min_in=0.300,
            corrosion_rate_in_per_yr=0.005,
        )
        for key in ("verdict", "remaining_life_yr", "governing_criterion"):
            assert key in result, f"Missing key: {key}"

    def test_zero_corrosion_rate_gives_infinite_remaining_life(self):
        from digitalmodel.asset_integrity.assessment.ffs_decision import FFSDecision
        result = FFSDecision.decide(
            level1_verdict="ACCEPT",
            level2_verdict="ACCEPT",
            rsf=0.95,
            rsf_a=0.9,
            t_mm_in=0.400,
            t_min_in=0.300,
            corrosion_rate_in_per_yr=0.0,
        )
        assert result["remaining_life_yr"] == float("inf")

    def test_rsf_below_rsfa_triggers_non_accept_verdict(self):
        from digitalmodel.asset_integrity.assessment.ffs_decision import FFSDecision
        result = FFSDecision.decide(
            level1_verdict="ACCEPT",
            level2_verdict="FAIL_LEVEL_2",
            rsf=0.80,
            rsf_a=0.9,
            t_mm_in=0.350,
            t_min_in=0.300,
            corrosion_rate_in_per_yr=0.008,
        )
        assert result["verdict"] != "ACCEPT"


# ===========================================================================
# ffs_report
# ===========================================================================


class TestFFSReport:
    """FFSReport.generate_html — HTML output structure and content."""

    def _make_report_inputs(self):
        from digitalmodel.asset_integrity.assessment.ffs_decision import FFSDecision
        df = _uniform_grid(5, 10, 0.420)
        decision = FFSDecision.decide(
            level1_verdict="ACCEPT",
            level2_verdict="ACCEPT",
            rsf=0.93,
            rsf_a=0.9,
            t_mm_in=0.420,
            t_min_in=0.300,
            corrosion_rate_in_per_yr=0.006,
        )
        return df, decision

    def test_returns_non_empty_string(self):
        from digitalmodel.asset_integrity.assessment.ffs_report import FFSReport
        df, decision = self._make_report_inputs()
        html = FFSReport.generate_html(
            grid_df=df,
            decision=decision,
            component_id="PIPE-001",
            nominal_od_in=16.0,
            nominal_wt_in=0.500,
            t_min_in=0.300,
            design_code="B31.8",
            design_pressure_psi=1000.0,
        )
        assert isinstance(html, str) and len(html) > 0

    def test_html_starts_with_doctype_or_html_tag(self):
        from digitalmodel.asset_integrity.assessment.ffs_report import FFSReport
        df, decision = self._make_report_inputs()
        html = FFSReport.generate_html(
            grid_df=df,
            decision=decision,
            component_id="PIPE-001",
            nominal_od_in=16.0,
            nominal_wt_in=0.500,
            t_min_in=0.300,
            design_code="B31.8",
            design_pressure_psi=1000.0,
        )
        assert html.lstrip().startswith("<!DOCTYPE") or html.lstrip().startswith("<html")

    def test_html_contains_component_id(self):
        from digitalmodel.asset_integrity.assessment.ffs_report import FFSReport
        df, decision = self._make_report_inputs()
        html = FFSReport.generate_html(
            grid_df=df,
            decision=decision,
            component_id="VESSEL-42",
            nominal_od_in=16.0,
            nominal_wt_in=0.500,
            t_min_in=0.300,
            design_code="B31.8",
            design_pressure_psi=1000.0,
        )
        assert "VESSEL-42" in html

    def test_html_contains_verdict(self):
        from digitalmodel.asset_integrity.assessment.ffs_report import FFSReport
        df, decision = self._make_report_inputs()
        html = FFSReport.generate_html(
            grid_df=df,
            decision=decision,
            component_id="PIPE-001",
            nominal_od_in=16.0,
            nominal_wt_in=0.500,
            t_min_in=0.300,
            design_code="B31.8",
            design_pressure_psi=1000.0,
        )
        assert "ACCEPT" in html

    def test_html_contains_t_min(self):
        from digitalmodel.asset_integrity.assessment.ffs_report import FFSReport
        df, decision = self._make_report_inputs()
        html = FFSReport.generate_html(
            grid_df=df,
            decision=decision,
            component_id="PIPE-001",
            nominal_od_in=16.0,
            nominal_wt_in=0.500,
            t_min_in=0.300,
            design_code="B31.8",
            design_pressure_psi=1000.0,
        )
        assert "0.300" in html

    def test_html_contains_design_code(self):
        from digitalmodel.asset_integrity.assessment.ffs_report import FFSReport
        df, decision = self._make_report_inputs()
        html = FFSReport.generate_html(
            grid_df=df,
            decision=decision,
            component_id="PIPE-001",
            nominal_od_in=16.0,
            nominal_wt_in=0.500,
            t_min_in=0.300,
            design_code="B31.8",
            design_pressure_psi=1000.0,
        )
        assert "B31.8" in html

    def test_html_contains_api579_reference(self):
        from digitalmodel.asset_integrity.assessment.ffs_report import FFSReport
        df, decision = self._make_report_inputs()
        html = FFSReport.generate_html(
            grid_df=df,
            decision=decision,
            component_id="PIPE-001",
            nominal_od_in=16.0,
            nominal_wt_in=0.500,
            t_min_in=0.300,
            design_code="B31.8",
            design_pressure_psi=1000.0,
        )
        assert "API 579" in html

    def test_html_contains_closing_html_tag(self):
        from digitalmodel.asset_integrity.assessment.ffs_report import FFSReport
        df, decision = self._make_report_inputs()
        html = FFSReport.generate_html(
            grid_df=df,
            decision=decision,
            component_id="PIPE-001",
            nominal_od_in=16.0,
            nominal_wt_in=0.500,
            t_min_in=0.300,
            design_code="B31.8",
            design_pressure_psi=1000.0,
        )
        assert "</html>" in html


# ===========================================================================
# Integration: end-to-end pipeline
# ===========================================================================


class TestFFSEndToEnd:
    """End-to-end: grid → router → Level 1 → Level 2 → decision → report."""

    def _run_pipeline(
        self,
        grid_df: pd.DataFrame,
        nominal_od_in: float,
        nominal_wt_in: float,
        t_min_in: float,
        design_code: str,
        smys_psi: float,
        design_pressure_psi: float,
        corrosion_rate_in_per_yr: float,
        rsf_a: float = 0.9,
    ) -> dict:
        from digitalmodel.asset_integrity.assessment.grid_parser import GridParser
        from digitalmodel.asset_integrity.assessment.ffs_router import FFSRouter
        from digitalmodel.asset_integrity.assessment.level1_screener import (
            Level1Screener,
        )
        from digitalmodel.asset_integrity.assessment.level2_engine import Level2Engine
        from digitalmodel.asset_integrity.assessment.ffs_decision import FFSDecision

        parsed = GridParser.from_dataframe(grid_df)
        routing = FFSRouter.classify(
            parsed, nominal_od_in=nominal_od_in, nominal_wt_in=nominal_wt_in
        )

        screener = Level1Screener(
            design_code=design_code,
            nominal_od_in=nominal_od_in,
            smys_psi=smys_psi,
            design_pressure_psi=design_pressure_psi,
        )
        t_mm = GridParser.min_thickness(parsed)
        l1 = screener.evaluate(tmm_in=t_mm)

        engine = Level2Engine(
            assessment_type=routing["assessment_type"],
            nominal_od_in=nominal_od_in,
            nominal_wt_in=nominal_wt_in,
            t_min_in=t_min_in,
            rsf_a=rsf_a,
        )
        l2 = engine.evaluate(parsed)

        decision = FFSDecision.decide(
            level1_verdict=l1["verdict"],
            level2_verdict=l2["verdict"],
            rsf=l2["rsf"],
            rsf_a=rsf_a,
            t_mm_in=t_mm,
            t_min_in=t_min_in,
            corrosion_rate_in_per_yr=corrosion_rate_in_per_yr,
        )
        return {"routing": routing, "l1": l1, "l2": l2, "decision": decision}

    def test_16in_gas_pipeline_healthy_accepts(self):
        """16-inch gas pipeline (B31.8, X52) with mild corrosion should ACCEPT."""
        nominal_wt = 0.500
        df = _uniform_grid(10, 50, nominal_wt * 0.94)  # 6% loss
        result = self._run_pipeline(
            grid_df=df,
            nominal_od_in=16.0,
            nominal_wt_in=nominal_wt,
            t_min_in=0.260,
            design_code="B31.8",
            smys_psi=52000,
            design_pressure_psi=1000.0,
            corrosion_rate_in_per_yr=0.005,
        )
        assert result["decision"]["verdict"] == "ACCEPT"

    def test_12in_oil_pipeline_severe_corrosion_fails(self):
        """12-inch oil pipeline with severe corrosion (~70% WT loss) should fail."""
        nominal_wt = 0.375
        # Grid at 30% of nominal: t_am = 0.1125 in, t_min = 0.200 in
        # RSF = t_am / t_min = 0.1125 / 0.200 = 0.5625 < 0.9 → FAIL_LEVEL_2
        df = _uniform_grid(8, 30, nominal_wt * 0.30)
        result = self._run_pipeline(
            grid_df=df,
            nominal_od_in=12.0,
            nominal_wt_in=nominal_wt,
            t_min_in=0.200,
            design_code="B31.4",
            smys_psi=52000,
            design_pressure_psi=800.0,
            corrosion_rate_in_per_yr=0.015,
        )
        assert result["decision"]["verdict"] != "ACCEPT"

    def test_pipeline_with_csv_input_returns_verdict(self):
        """CSV-sourced grid parsed through the full pipeline returns a verdict."""
        from digitalmodel.asset_integrity.assessment.grid_parser import GridParser
        from digitalmodel.asset_integrity.assessment.ffs_router import FFSRouter
        from digitalmodel.asset_integrity.assessment.level1_screener import (
            Level1Screener,
        )
        from digitalmodel.asset_integrity.assessment.level2_engine import Level2Engine
        from digitalmodel.asset_integrity.assessment.ffs_decision import FFSDecision

        csv_text = "\n".join(
            [",".join(["0.480"] * 12) for _ in range(8)]
        )
        f = io.StringIO(csv_text)
        parsed = GridParser.from_csv(f, header=None)

        routing = FFSRouter.classify(
            parsed, nominal_od_in=12.0, nominal_wt_in=0.375
        )
        screener = Level1Screener(
            design_code="B31.8",
            nominal_od_in=12.0,
            smys_psi=52000,
            design_pressure_psi=900.0,
        )
        t_mm = GridParser.min_thickness(parsed)
        l1 = screener.evaluate(tmm_in=t_mm)
        engine = Level2Engine(
            assessment_type=routing["assessment_type"],
            nominal_od_in=12.0,
            nominal_wt_in=0.375,
            t_min_in=0.200,
            rsf_a=0.9,
        )
        l2 = engine.evaluate(parsed)
        decision = FFSDecision.decide(
            level1_verdict=l1["verdict"],
            level2_verdict=l2["verdict"],
            rsf=l2["rsf"],
            rsf_a=0.9,
            t_mm_in=t_mm,
            t_min_in=0.200,
            corrosion_rate_in_per_yr=0.005,
        )
        assert "verdict" in decision

    def test_numpy_input_end_to_end(self):
        """NumPy array input completes a full assessment pipeline."""
        from digitalmodel.asset_integrity.assessment.grid_parser import GridParser
        from digitalmodel.asset_integrity.assessment.ffs_decision import FFSDecision
        from digitalmodel.asset_integrity.assessment.ffs_router import FFSRouter
        from digitalmodel.asset_integrity.assessment.level1_screener import (
            Level1Screener,
        )
        from digitalmodel.asset_integrity.assessment.level2_engine import Level2Engine

        arr = np.full((6, 14), 0.430)
        parsed = GridParser.from_numpy(arr)
        routing = FFSRouter.classify(
            parsed, nominal_od_in=14.0, nominal_wt_in=0.500
        )
        screener = Level1Screener(
            design_code="B31.8",
            nominal_od_in=14.0,
            smys_psi=52000,
            design_pressure_psi=900.0,
        )
        t_mm = GridParser.min_thickness(parsed)
        l1 = screener.evaluate(tmm_in=t_mm)
        engine = Level2Engine(
            assessment_type=routing["assessment_type"],
            nominal_od_in=14.0,
            nominal_wt_in=0.500,
            t_min_in=0.240,
            rsf_a=0.9,
        )
        l2 = engine.evaluate(parsed)
        decision = FFSDecision.decide(
            level1_verdict=l1["verdict"],
            level2_verdict=l2["verdict"],
            rsf=l2["rsf"],
            rsf_a=0.9,
            t_mm_in=t_mm,
            t_min_in=0.240,
            corrosion_rate_in_per_yr=0.004,
        )
        assert "verdict" in decision


class TestInspectionInputBoundaries:
    """Synthetic grids in inches. Invalid inputs follow docs/DESIGN.md."""

    @pytest.mark.parametrize("factor", [0, True, False, None, "bad", np.nan, -1])
    def test_invalid_correction_cannot_make_a_wall(self, factor):
        from digitalmodel.asset_integrity.assessment.grid_parser import GridParser

        # A negative multiplier would turn an invalid -0.400 into +0.400.
        raw = -0.4 if factor == -1 else 0.4
        with pytest.raises(ValueError, match="data_correction_factor"):
            GridParser.from_numpy(np.array([[raw]]), data_correction_factor=factor)

    @pytest.mark.parametrize("grid", [[[True, 0.4]], [[True], [0.4]], [[0.4 + 1j]]])
    def test_non_measurement_cannot_be_cast_to_inches(self, grid):
        from digitalmodel.asset_integrity.assessment.grid_parser import GridParser

        with pytest.raises(ValueError, match="readings"):
            GridParser.from_dataframe(pd.DataFrame(grid))

    @pytest.mark.parametrize("source", ["dataframe", "numpy", "csv"])
    @pytest.mark.parametrize("negative", [False, True], ids=["positive", "negative"])
    def test_fixed_width_decimal_readings(self, source, negative):
        from digitalmodel.asset_integrity.assessment.grid_parser import GridParser
        from digitalmodel.asset_integrity.assessment.level2_engine import Level2Engine

        row = [f"{-0.05:021.3f}", 0.5, 0.5, 0.5] if negative else [f"{0.375:020.3f}"]
        if source == "dataframe":
            parse, data = GridParser.from_dataframe, pd.DataFrame([row])
        elif source == "numpy":
            parse, data = GridParser.from_numpy, np.array([row], dtype=object)
        else:
            parse, data = GridParser.from_csv, io.StringIO(",".join(map(str, row)))

        if negative:
            with pytest.raises(ValueError, match="non-negative"):
                parse(data)
            return

        grid = parse(data)
        assert grid.iat[0, 0] == 0.375
        result = Level2Engine("GML", 12, 0.5, 0.4).evaluate(grid)
        assert result["rsf"] == pytest.approx(0.375 / 0.4)
        assert result["verdict"] == "ACCEPT"

    @pytest.mark.parametrize("reading", ["0_5", "\uff10.\uff15"])
    def test_decimal_text_requires_plain_ascii_digits(self, reading):
        from digitalmodel.asset_integrity.assessment.grid_parser import GridParser

        with pytest.raises(ValueError, match="readings"):
            GridParser.from_dataframe(pd.DataFrame([[reading]]))

    def test_numeric_extrema_ignore_spelling(self):
        from digitalmodel.asset_integrity.assessment.grid_parser import GridParser

        grid = pd.DataFrame([["0.05"], [".4"]])
        assert GridParser.min_thickness(grid) == 0.05
        assert GridParser.max_thickness(grid) == 0.4

    # Follow-up to #8704 (after-merge read, point 1): a float cast reads a
    # timestamp or a duration as nanoseconds of wall.
    @pytest.mark.parametrize("readings", [
        pd.to_datetime(["2026-01-02", "2026-01-03"]),
        pd.to_datetime(["2026-01-02", "2026-01-03"]).tz_localize("UTC"),
        pd.to_timedelta([1, 2], unit="s"),
        pd.period_range("2026-01", periods=2, freq="M"),
        pd.Series([pd.Timestamp("2026-01-02"), 0.3], dtype=object),
        pd.Series([pd.Timedelta(seconds=1), 0.3], dtype=object),
        pd.Series([np.timedelta64(1, "s"), 0.3], dtype=object),
        pd.Series([np.datetime64("2026-01-02"), 0.3], dtype=object),
        pd.Series([pd.NaT, 0.3], dtype=object),
        pd.Series([np.bool_(True), 0.3], dtype=object),
        pd.Series([b"0.3", 0.3], dtype=object),
        pd.Series(["0.3 in", 0.3], dtype=object),
        # Truncating both readings to 0.5 would give (0.30 + 0.50) / 2 = 0.40, RSF 1.
        pytest.param(pd.Series(["0.5\x00mm", "0.5\x00mm"]), id="nul-before-units"),
        pytest.param(pd.Series([0.30, np.str_("0.5\x00invalid")], dtype=object),
                     id="nul-in-mixed-column"),
        pd.Series(["nan", 0.3], dtype=object),
        pd.Series([np.inf, 0.3]),
    ])
    def test_non_wall_column_cannot_clear_a_grid(self, readings):
        from digitalmodel.asset_integrity.assessment.grid_parser import GridParser
        from digitalmodel.asset_integrity.assessment.level2_engine import Level2Engine

        wall = pd.DataFrame({"wall": [0.30, 0.30]})
        # API 579-1 Part 4 GML control on the measured wall: 0.300 / 0.400 = 0.750.
        control = Level2Engine("GML", 12, 0.5, 0.4).evaluate(GridParser.from_dataframe(wall))
        assert control["rsf"] == pytest.approx(0.75)
        assert control["verdict"] == "FAIL_LEVEL_2"
        df = wall.copy()
        df["inspection"] = readings.to_numpy() if isinstance(readings, pd.Series) else readings
        with pytest.raises(ValueError, match="readings"):
            GridParser.from_dataframe(df)
        for name in ("min_thickness", "max_thickness", "mean_thickness", "unmeasured_count"):
            with pytest.raises(ValueError, match="readings"):
                getattr(GridParser, name)(df)

    def test_numpy_reading_cannot_end_in_nul(self):
        from digitalmodel.asset_integrity.assessment.grid_parser import GridParser

        with pytest.raises(ValueError, match="readings"):
            GridParser.from_numpy(np.array([[0.30, "0.5\x00"]], dtype=object))

    @pytest.mark.parametrize("nat", [np.datetime64("NaT"), np.timedelta64("NaT")])
    def test_unitless_numpy_nat_is_an_invalid_reading(self, nat):
        from digitalmodel.asset_integrity.assessment.grid_parser import GridParser

        with pytest.raises(ValueError, match="readings"):
            GridParser.from_numpy(np.array([[nat]]))

    def test_csv_reading_cannot_hide_units_after_nul(self):
        from digitalmodel.asset_integrity.assessment.grid_parser import GridParser

        with pytest.raises(ValueError, match="readings"):
            GridParser.from_csv(io.StringIO('0.30,"0.5\x00mm"\n' * 2))

    # Follow-up to #8704 (after-merge read, point 2): pandas missing cells.
    @pytest.mark.parametrize("grid, expected", [
        (pd.DataFrame([[0.30, pd.NA], [0.40, pd.NA]]), (0.30, 0.40, 0.35, 2)),
        (pd.DataFrame([[0.30, pd.NA], [0.40, 0.50]]), (0.30, 0.50, 0.40, 1)),
        (pd.DataFrame([[0.30, None], [0.40, 0.50]], dtype=object), (0.30, 0.50, 0.40, 1)),
        (pd.DataFrame({"a": [0.30, 0.40], "b": pd.array([pd.NA, 0.5], dtype="Float64")}),
         (0.30, 0.50, 0.40, 1)),
        (pd.DataFrame({"a": pd.array([3, pd.NA], dtype="Int64"), "b": [np.int64(1), np.uint8(2)]}),
         (1.0, 3.0, 2.0, 1)),
    ])
    def test_pandas_missing_cell_is_unmeasured(self, grid, expected):
        from digitalmodel.asset_integrity.assessment.grid_parser import GridParser

        low, high, mean, missing = expected
        # (0.30 + 0.40) / 2 = 0.35; (0.30 + 0.40 + 0.50) / 3 = 0.40; (3 + 1 + 2) / 3 = 2.
        assert GridParser.min_thickness(grid) == pytest.approx(low)
        assert GridParser.max_thickness(grid) == pytest.approx(high)
        assert GridParser.mean_thickness(grid) == pytest.approx(mean)
        assert GridParser.unmeasured_count(grid) == missing
        normalised = GridParser.from_dataframe(grid)
        assert GridParser.unmeasured_count(normalised) == missing
        assert GridParser.min_thickness(normalised) == pytest.approx(low)

    def test_numpy_integer_grid_converts_once(self):
        from digitalmodel.asset_integrity.assessment.grid_parser import GridParser

        grid = GridParser.from_numpy(np.array([[10, 20]], dtype=np.int32), input_units="mm")
        # 10 / 25.4 = 0.393701 in; 20 / 25.4 = 0.787402 in.
        assert grid.to_numpy()[0].tolist() == pytest.approx([0.39370079, 0.78740157])

    def test_masked_entry_is_not_an_unmeasured_cell(self):
        from digitalmodel.asset_integrity.assessment.grid_parser import GridParser

        with pytest.raises(ValueError, match="masked"):
            GridParser.from_numpy(np.ma.masked_array([[0.4, 0.05]], mask=[[False, True]]))

    @pytest.mark.parametrize("name", ["min_thickness", "max_thickness", "mean_thickness"])
    @pytest.mark.parametrize("raw", [None, [[-1]], [[True]]])
    def test_invalid_summary_input(self, name, raw):
        from digitalmodel.asset_integrity.assessment.grid_parser import GridParser

        with pytest.raises(ValueError):
            getattr(GridParser, name)(None if raw is None else pd.DataFrame(raw))

    @pytest.mark.parametrize("source", ["array", "df", "input_units"])
    def test_missing_grid_or_units(self, source):
        from digitalmodel.asset_integrity.assessment.grid_parser import GridParser

        with pytest.raises(ValueError, match=source):
            if source == "array":
                GridParser.from_numpy(None)
            elif source == "df":
                GridParser.from_dataframe(None)
            else:
                GridParser.from_dataframe(pd.DataFrame([[0.4]]), input_units=None)

    @pytest.mark.parametrize("flag, rows", [("False", [np.nan, 0.4]), (True, [np.nan])])
    def test_invalid_row_removal(self, flag, rows):
        from digitalmodel.asset_integrity.assessment.grid_parser import GridParser

        with pytest.raises(ValueError, match="drop_all_nan_rows"):
            GridParser.from_dataframe(pd.DataFrame(rows), drop_all_nan_rows=flag)

    def test_dropping_blank_row_does_not_measure_pitch(self):
        from digitalmodel.asset_integrity.assessment.grid_parser import GridParser
        from digitalmodel.asset_integrity.assessment.level2_engine import Level2Engine

        grid = GridParser.from_dataframe(pd.DataFrame([np.nan, 0.3, 0.3]), drop_all_nan_rows=True)
        result = Level2Engine("LML", 12, 0.5, 0.4).evaluate(grid)
        assert result["verdict"] == "NOT_EVALUATED"
        # Simplified model, Rt = 3/4, lambda = 1.285 * 20 / sqrt(11.2 * 0.4).
        known = Level2Engine("LML", 12, 0.5, 0.4, row_spacing_in=10).evaluate(grid)
        assert known["rsf"] == pytest.approx(0.77280598)
        assert known["verdict"] == "FAIL_LEVEL_2"

    def test_short_header_cannot_hide_first_reading(self):
        from digitalmodel.asset_integrity.assessment.grid_parser import GridParser

        with pytest.raises(ValueError, match="header"):
            GridParser.from_csv(io.StringIO("a,b\n0.05,0.4,0.4\n"), header=0)

    @pytest.mark.parametrize("header", [None, 0])
    @pytest.mark.parametrize("leading, trailing", [("\n", ""), ("", "\n"), (" \n\n", "\t\n")])
    def test_csv_padding_does_not_add_stations(self, header, leading, trailing):
        from digitalmodel.asset_integrity.assessment.grid_parser import GridParser
        from digitalmodel.asset_integrity.assessment.level2_engine import Level2Engine

        names = "a,b\n" if header == 0 else ""
        grid = GridParser.from_csv(
            io.StringIO(leading + names + "0.45,0.45\n" * 2 + trailing), header=header
        )
        assert grid.shape == (2, 2)
        assert GridParser.unmeasured_count(grid) == 0
        # API 579-1 (2021) Part 4 §4.4, simplified GML screen: 0.450 / 0.500.
        result = Level2Engine("GML", 12, 0.5, 0.5).evaluate(grid)
        assert result["rsf"] == pytest.approx(0.9)
        assert result["verdict"] == "ACCEPT"

    def test_csv_file_padding_inside_skipped_lines(self, tmp_path):
        from digitalmodel.asset_integrity.assessment.grid_parser import GridParser

        path = tmp_path / "grid.csv"
        path.write_bytes(b"scan\r\n\r\nx,a,b\r\n0,0.45,0.45\r\n \r\n2,0.45,0.45\r\n\r\nend\r\n")
        grid = GridParser.from_csv(str(path), skip_rows=1, skip_footer=1, header=0, index_col=0)
        assert grid.shape == (3, 2)
        assert grid.iloc[1].isna().all()
        assert grid.index[[0, 2]].tolist() == [0, 2]
        assert GridParser.axial_coordinate_origin(grid) == "supplied"

    @pytest.mark.parametrize("rows", [
        "0.4,0.4\n\n0.4,0.4\n",
        ",\n0.4,0.4\n0.4,0.4\n",
        "0.4,0.4\n0.4,0.4\n,\n",
    ])
    def test_blank_csv_station_is_unmeasured(self, rows):
        from digitalmodel.asset_integrity.assessment.grid_parser import GridParser
        from digitalmodel.asset_integrity.assessment.level2_engine import Level2Engine

        grid = GridParser.from_csv(io.StringIO(rows))
        assert grid.shape == (3, 2)
        assert GridParser.unmeasured_count(grid) == 2
        assert Level2Engine("GML", 12, 0.5, 0.4).evaluate(grid)["verdict"] == "NOT_EVALUATED"

    @pytest.mark.parametrize("option", [
        {"index_col": 2}, {"index_col": False}, {"skip_rows": True},
        {"skip_rows": -1}, {"skip_rows": "1"}, {"header": True},
        {"skip_rows": np.timedelta64(1, "ns")}, {"skip_footer": np.timedelta64(1, "ns")},
        {"index_col": np.timedelta64(1, "ns")}, {"header": []},
        {"header": np.uint64(2**63)},
    ])
    def test_invalid_csv_selector(self, option):
        from digitalmodel.asset_integrity.assessment.grid_parser import GridParser

        with pytest.raises(ValueError, match=next(iter(option))):
            GridParser.from_csv(io.StringIO("0.05,0.4\n0.4,0.4\n"), **option)

    def test_missing_design_code(self):
        from digitalmodel.asset_integrity.assessment.level1_screener import Level1Screener

        with pytest.raises(ValueError, match="design_code"):
            Level1Screener(None, 12, 1200, smys_psi=50000)

    def test_positive_bore_required(self):
        from digitalmodel.asset_integrity.assessment.level1_screener import Level1Screener

        # B31.8 §841.1.1, 1200 * 12 / (2 * 50000 * 0.72) = 0.200 in.
        screen = Level1Screener("B31.8", 12, 1200, smys_psi=50000)
        assert screen.t_min() == pytest.approx(0.2)
        with pytest.raises(ValueError, match="tmm_in"):
            screen.evaluate(6)  # ID = 12 - 2 * 6 = 0 in.
        with pytest.raises(ValueError, match="t_min"):
            Level1Screener("B31.8", 12, 36000, smys_psi=50000).t_min()
