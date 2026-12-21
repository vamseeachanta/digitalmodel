"""Tests for AQWAResultExtractor (WRK-027)."""
from __future__ import annotations

from dataclasses import fields as dataclass_fields
from pathlib import Path
from unittest.mock import MagicMock, patch

import pytest

from digitalmodel.hydrodynamics.diffraction.aqwa_runner import (
    AQWARunResult,
    AQWARunStatus,
)
from digitalmodel.hydrodynamics.diffraction.aqwa_result_extractor import (
    AQWAExtractionResult,
    AQWAResultExtractor,
)


# ---------------------------------------------------------------------------
# TestAQWAExtractionResult
# ---------------------------------------------------------------------------


class TestAQWAExtractionResult:
    """Test AQWAExtractionResult dataclass defaults and structure."""

    def test_defaults(self) -> None:
        er = AQWAExtractionResult(success=False)
        assert er.success is False
        assert er.results is None
        assert er.lis_file is None
        assert er.error_message is None

    def test_success_state(self, mock_diffraction_results) -> None:
        lis = Path("/tmp/analysis/output.LIS")
        er = AQWAExtractionResult(
            success=True,
            results=mock_diffraction_results,
            lis_file=lis,
        )
        assert er.success is True
        assert er.results is not None
        assert er.lis_file == lis

    def test_is_dataclass(self) -> None:
        field_names = {f.name for f in dataclass_fields(AQWAExtractionResult)}
        assert "success" in field_names
        assert "results" in field_names
        assert "lis_file" in field_names
        assert "error_message" in field_names


# ---------------------------------------------------------------------------
# TestAQWAResultExtractor
# ---------------------------------------------------------------------------


class TestAQWAResultExtractor:
    """Test AQWAResultExtractor.find_lis_file and extract methods."""

    # -- find_lis_file -------------------------------------------------------

    def test_find_lis_file_found(self, tmp_path: Path) -> None:
        lis = tmp_path / "results.LIS"
        lis.touch()
        extractor = AQWAResultExtractor(
            vessel_name="TestVessel", water_depth=100.0
        )
        found = extractor.find_lis_file(tmp_path)
        assert found == lis

    def test_find_lis_file_not_found(self, tmp_path: Path) -> None:
        (tmp_path / "readme.txt").touch()
        extractor = AQWAResultExtractor(
            vessel_name="TestVessel", water_depth=100.0
        )
        found = extractor.find_lis_file(tmp_path)
        assert found is None

    def test_find_lis_file_prefers_lis_extension(self, tmp_path: Path) -> None:
        (tmp_path / "alpha.LIS").touch()
        (tmp_path / "beta.lis").touch()
        extractor = AQWAResultExtractor(
            vessel_name="TestVessel", water_depth=100.0
        )
        found = extractor.find_lis_file(tmp_path)
        # Should return first sorted match from the first matching pattern
        assert found is not None
        assert found.suffix in (".LIS", ".lis")

    # -- extract error cases -------------------------------------------------

    def test_extract_failed_run_returns_error(self, tmp_path: Path) -> None:
        run_result = AQWARunResult(
            status=AQWARunStatus.FAILED,
            output_dir=tmp_path,
            error_message="Solver crashed",
        )
        extractor = AQWAResultExtractor(
            vessel_name="TestVessel", water_depth=100.0
        )
        result = extractor.extract(run_result)
        assert result.success is False
        assert result.error_message is not None

    def test_extract_no_output_dir(self) -> None:
        run_result = AQWARunResult(
            status=AQWARunStatus.COMPLETED, output_dir=None
        )
        extractor = AQWAResultExtractor(
            vessel_name="TestVessel", water_depth=100.0
        )
        result = extractor.extract(run_result)
        assert result.success is False
        assert "output_dir" in result.error_message.lower()

    def test_extract_no_lis_file(self, tmp_path: Path) -> None:
        (tmp_path / "readme.txt").touch()
        run_result = AQWARunResult(
            status=AQWARunStatus.COMPLETED, output_dir=tmp_path
        )
        extractor = AQWAResultExtractor(
            vessel_name="TestVessel", water_depth=100.0
        )
        result = extractor.extract(run_result)
        assert result.success is False
        assert "lis" in result.error_message.lower()

    # -- extract happy path --------------------------------------------------

    def test_extract_happy_path_mocked(
        self, tmp_path: Path, mock_diffraction_results
    ) -> None:
        lis = tmp_path / "output.LIS"
        lis.touch()
        run_result = AQWARunResult(
            status=AQWARunStatus.COMPLETED,
            output_dir=tmp_path,
        )

        mock_converter = MagicMock()
        mock_converter.convert_to_unified_schema.return_value = (
            mock_diffraction_results
        )

        with patch(
            "digitalmodel.hydrodynamics.diffraction.aqwa_result_extractor.AQWAConverter",
            return_value=mock_converter,
        ) as mock_cls:
            extractor = AQWAResultExtractor(
                vessel_name="TestVessel", water_depth=100.0
            )
            result = extractor.extract(run_result)

        # No input deck is recorded and none lies beside the listing (#2107).
        mock_cls.assert_called_once_with(
            analysis_folder=tmp_path,
            vessel_name="TestVessel",
            lis_file=lis,
            run_deck=None,
        )
        mock_converter.convert_to_unified_schema.assert_called_once_with(
            water_depth=100.0
        )
        assert result.success is True
        assert result.results is mock_diffraction_results
        assert result.lis_file == lis

    # -- extract converter exception -----------------------------------------

    def test_extract_converter_exception(self, tmp_path: Path) -> None:
        lis = tmp_path / "output.LIS"
        lis.touch()
        run_result = AQWARunResult(
            status=AQWARunStatus.COMPLETED, output_dir=tmp_path
        )

        with patch(
            "digitalmodel.hydrodynamics.diffraction.aqwa_result_extractor.AQWAConverter",
            side_effect=Exception("LIS parse error"),
        ):
            extractor = AQWAResultExtractor(
                vessel_name="TestVessel", water_depth=100.0
            )
            result = extractor.extract(run_result)

        assert result.success is False
        assert "LIS parse error" in result.error_message


# ---------------------------------------------------------------------------
# Listing names are matched case-insensitively (review of #5002, D1-04)
# ---------------------------------------------------------------------------


def test_upper_case_listing_matches_lower_case_deck(tmp_path: Path) -> None:
    from digitalmodel.hydrodynamics.diffraction.aqwa_runner import (
        AQWARunConfig,
        AQWARunner,
    )

    listing = tmp_path / "VESSEL.LIS"
    listing.write_text("listing\n", encoding="utf-8")
    runner = AQWARunner(AQWARunConfig(output_dir=tmp_path))
    assert runner._capture_lis_file(tmp_path, expected_stem="vessel") == listing
    mixed = tmp_path / "other.Lis"
    mixed.write_text("listing\n", encoding="utf-8")
    assert runner._capture_lis_file(tmp_path, expected_stem="OTHER") == mixed

    run = AQWARunResult(
        status=AQWARunStatus.COMPLETED, output_dir=tmp_path, spec_name="vessel"
    )
    run.input_file = tmp_path / "vessel.dat"
    selected, reason = AQWAResultExtractor(water_depth=100.0)._select_lis_file(run)
    assert reason is None
    assert selected == listing


def test_listings_differing_only_in_case_are_refused(tmp_path: Path) -> None:
    # Second review of #5002, finding 3: with an old VESSEL.LIS and a new
    # vessel.LIS the extractor must not pick one by name order.
    (tmp_path / "VESSEL.LIS").write_text("old\n", encoding="utf-8")
    (tmp_path / "vessel.LIS").write_text("new\n", encoding="utf-8")
    if len({p.name for p in tmp_path.iterdir()}) < 2:
        pytest.skip("case-insensitive file system")
    run = AQWARunResult(
        status=AQWARunStatus.COMPLETED, output_dir=tmp_path, spec_name="vessel"
    )
    run.input_file = tmp_path / "vessel.dat"
    selected, reason = AQWAResultExtractor(water_depth=100.0)._select_lis_file(run)
    assert selected is None
    assert "Ambiguous" in reason
