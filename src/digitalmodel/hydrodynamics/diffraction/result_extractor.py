"""Bridge RunResult -> DiffractionResults via OrcaWaveConverter (WRK-030).

Finds model output files (``.sim`` / ``.dat``) in the run output directory
and delegates to ``OrcaWaveConverter`` for result extraction.
"""
from __future__ import annotations

from dataclasses import dataclass
from pathlib import Path
from typing import Any

from digitalmodel.hydrodynamics.diffraction.orcawave_runner import RunResult, RunStatus
from digitalmodel.hydrodynamics.diffraction.output_schemas import (
    DiffractionResults,
    require_water_depth,
)

# The converter imports OrcFxAPI, so it is resolved on first use rather
# than at module import (issue #2526). Tests may bind it to a fake.
_UNRESOLVED = object()
OrcaWaveConverter: Any = _UNRESOLVED


def _converter_class() -> Any:
    """Return the OrcaWave converter class, or ``None`` without OrcFxAPI."""
    global OrcaWaveConverter
    if OrcaWaveConverter is _UNRESOLVED:
        from digitalmodel.hydrodynamics.diffraction import solver

        OrcaWaveConverter = solver.OrcaWaveConverter
    return OrcaWaveConverter


def __getattr__(name: str) -> Any:
    if name == "CONVERTER_AVAILABLE":
        return _converter_class() is not None
    raise AttributeError(f"module {__name__!r} has no attribute {name!r}")

MODEL_FILE_PATTERNS = ["*.sim", "*.dat"]


@dataclass
class ExtractionResult:
    """Result of bridging a RunResult to DiffractionResults."""

    success: bool
    results: DiffractionResults | None = None
    model_file: Path | None = None
    error_message: str | None = None


class ResultExtractor:
    """Extract DiffractionResults from an OrcaWave RunResult."""

    def __init__(
        self,
        vessel_name: str | None = None,
        water_depth: float | None = None,
    ) -> None:
        self._vessel_name = vessel_name
        self._water_depth = water_depth

    def extract(self, run_result: RunResult) -> ExtractionResult:
        """Convert a RunResult into DiffractionResults.

        Returns an ExtractionResult with success=False and a descriptive
        error_message if any step fails.
        """
        if run_result.status != RunStatus.COMPLETED:
            return ExtractionResult(
                success=False,
                error_message=f"Run {run_result.status.value}: {run_result.error_message or 'not completed'}",
            )
        if run_result.diffraction_results is not None:
            return ExtractionResult(
                success=True, results=run_result.diffraction_results, model_file=run_result.owr_path,
            )

        model_file = run_result.data_file
        if model_file is None and run_result.owr_path is not None:
            return ExtractionResult(success=False, error_message="No model file recorded with OWR results")
        if model_file is None and run_result.output_dir is None:
            return ExtractionResult(
                success=False,
                error_message="RunResult has no output_dir set",
            )

        if model_file is None:
            model_file = self.find_model_file(run_result.output_dir)
        if model_file is None or not model_file.is_file():
            return ExtractionResult(
                success=False,
                error_message=f"No model file found in {run_result.output_dir}",
            )

        try:
            water_depth = self._extract_water_depth(run_result)
        except ValueError as exc:
            return ExtractionResult(
                success=False, model_file=model_file, error_message=str(exc)
            )

        converter_class = _converter_class()
        if converter_class is None:
            return ExtractionResult(
                success=False,
                model_file=model_file,
                error_message=(
                    "OrcaWaveConverter requires OrcFxAPI, which is not "
                    "installed on this host"
                ),
            )

        try:
            converter = converter_class(
                model_file=model_file,
                vessel_name=self._vessel_name,
            )
            results = converter.convert_to_unified_schema(water_depth=water_depth)
        except Exception as exc:
            return ExtractionResult(
                success=False,
                model_file=model_file,
                error_message=str(exc),
            )

        return ExtractionResult(
            success=True,
            results=results,
            model_file=model_file,
        )

    def find_model_file(self, output_dir: Path) -> Path | None:
        """Locate the primary model output file in *output_dir*.

        Prefers ``.sim`` over ``.dat``.
        """
        for pattern in MODEL_FILE_PATTERNS:
            matches = sorted(output_dir.glob(pattern))
            if matches:
                return matches[0]
        return None

    def _extract_water_depth(self, run_result: RunResult) -> float:
        """Return the depth given here, else the depth the runner recorded.

        Raises ValueError when neither is known; no default is assumed.
        """
        depth = self._water_depth
        if depth is None:
            depth = run_result.water_depth
        return require_water_depth(depth)
