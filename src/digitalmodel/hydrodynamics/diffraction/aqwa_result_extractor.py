"""Bridge AQWARunResult -> DiffractionResults via AQWAConverter (WRK-028).

Finds AQWA ``.LIS`` output files in the run output directory and delegates
to ``AQWAConverter`` for result extraction.
"""
from __future__ import annotations

from dataclasses import dataclass
from pathlib import Path

from digitalmodel.hydrodynamics.diffraction.aqwa_converter import AQWAConverter
from digitalmodel.hydrodynamics.diffraction.aqwa_deck_check import (
    find_companion_deck,
)
from digitalmodel.hydrodynamics.diffraction.aqwa_runner import (
    AQWARunResult,
    AQWARunStatus,
)
from digitalmodel.hydrodynamics.diffraction.output_schemas import (
    DiffractionResults,
    require_water_depth,
)

LIS_FILE_PATTERNS = ["*.LIS", "*.lis"]


@dataclass
class AQWAExtractionResult:
    """Result of bridging an AQWARunResult to DiffractionResults."""

    success: bool
    results: DiffractionResults | None = None
    lis_file: Path | None = None
    error_message: str | None = None
    # Whether the listing grid was compared with the run's deck (#2107);
    # see ``aqwa_deck_check`` for the statuses.
    deck_check: dict | None = None


class AQWAResultExtractor:
    """Extract DiffractionResults from an AQWA AQWARunResult."""

    def __init__(
        self,
        vessel_name: str | None = None,
        water_depth: float | None = None,
    ) -> None:
        self._vessel_name = vessel_name
        self._water_depth = water_depth

    def extract(self, run_result: AQWARunResult) -> AQWAExtractionResult:
        """Convert an AQWARunResult into DiffractionResults.

        Returns an AQWAExtractionResult with success=False and a descriptive
        error_message if any step fails.
        """
        if run_result.status == AQWARunStatus.FAILED:
            return AQWAExtractionResult(
                success=False,
                error_message=f"Run failed: {run_result.error_message or 'unknown'}",
            )
        if run_result.status != AQWARunStatus.COMPLETED:
            # D1-05: only a completed solver run has results of its own; a
            # cancelled, dry-run, pending or running result must not adopt
            # whatever listing is present in the output directory.
            return AQWAExtractionResult(
                success=False,
                error_message=(
                    f"Run status is {getattr(run_result.status, 'value', run_result.status)}; extraction "
                    "requires a completed AQWA run"
                ),
            )

        if run_result.output_dir is None:
            return AQWAExtractionResult(
                success=False,
                error_message="AQWARunResult has no output_dir set",
            )

        lis_file, selection_error = self._select_lis_file(run_result)
        if lis_file is None:
            return AQWAExtractionResult(
                success=False,
                error_message=selection_error,
            )

        try:
            water_depth = self._extract_water_depth(run_result)
        except ValueError as exc:
            return AQWAExtractionResult(
                success=False, lis_file=lis_file, error_message=str(exc)
            )
        vessel_name = self._vessel_name or run_result.spec_name or "AQWA_Vessel"

        try:
            converter = AQWAConverter(
                analysis_folder=Path(run_result.output_dir),
                vessel_name=vessel_name,
                lis_file=lis_file,
                run_deck=self._select_deck(run_result, lis_file),
            )
            results = converter.convert_to_unified_schema(water_depth=water_depth)
        except Exception as exc:
            return AQWAExtractionResult(
                success=False,
                lis_file=lis_file,
                error_message=str(exc),
            )

        return AQWAExtractionResult(
            success=True,
            results=results,
            lis_file=lis_file,
            deck_check=converter.deck_check,
        )

    @staticmethod
    def _select_deck(run_result: AQWARunResult, lis_file: Path) -> Path | None:
        """Return the run's input deck, else the ``.dat`` beside the listing.

        The runner records ``input_file``; a relative one is resolved
        against the run directory for bare names. Raises
        ValueError when the recorded deck is missing, so a run is never
        reported as unchecked because its deck path was wrong.
        """
        if run_result.input_file is not None:
            deck = Path(run_result.input_file)
            if deck.parent == Path('.') or (not deck.is_absolute() and not deck.is_file()):
                deck = Path(run_result.output_dir) / deck
            if deck.suffix.casefold() == ".dat":
                if not deck.is_file():
                    raise ValueError(f"Recorded AQWA input deck not found: {deck}")
                return deck
        return find_companion_deck(lis_file)

    def _select_lis_file(
        self, run_result: AQWARunResult
    ) -> tuple[Path | None, str | None]:
        """Select the listing that belongs to *run_result* (D1-04).

        The runner-captured ``lis_file`` takes precedence. Otherwise the
        listing named after the input deck is required when the deck is
        known, and a single unambiguous listing is required when it is not.
        Returns ``(path, None)`` or ``(None, reason)``.
        """
        output_dir = Path(run_result.output_dir)
        if run_result.lis_file is not None:
            # The runner captures the listing as output_dir / name, so a
            # relative output directory is already part of the path; only a
            # bare name is resolved against output_dir.
            lis_file = Path(run_result.lis_file)
            if lis_file.parent == Path('.') or (not lis_file.is_absolute() and not lis_file.is_file()):
                lis_file = output_dir / lis_file
            if not lis_file.is_file():
                return None, f"Captured .LIS file not found: {lis_file}"
            return lis_file, None

        candidates = sorted(
            p
            for p in (output_dir.iterdir() if output_dir.is_dir() else ())
            if p.is_file() and p.suffix.casefold() == ".lis"
        )
        if not candidates:
            return None, f"No .LIS file found in {output_dir}"
        if run_result.input_file is not None:
            stem = Path(run_result.input_file).stem
            # Case-insensitive: AQWA may upper-case the deck name.
            named = [p for p in candidates if p.stem.casefold() == stem.casefold()]
            if not named:
                return None, (
                    f"No .LIS file named after input deck '{stem}' in {output_dir}"
                )
            if len(named) > 1:
                # Names differing only in case (an old VESSEL.LIS beside a new
                # vessel.LIS) cannot be told apart by name; none is chosen.
                return None, (
                    f"Ambiguous AQWA output in {output_dir}: "
                    f"{[p.name for p in named]} all match input deck '{stem}'"
                )
            return named[0], None
        if len(candidates) > 1:
            return None, (
                f"Ambiguous AQWA output in {output_dir}: "
                f"{[p.name for p in candidates]}"
            )
        return candidates[0], None

    def find_lis_file(self, output_dir: Path) -> Path | None:
        """Locate the primary .LIS output file in *output_dir*.

        Searches for both upper- and lower-case extensions.
        """
        for pattern in LIS_FILE_PATTERNS:
            matches = sorted(output_dir.glob(pattern))
            if matches:
                return matches[0]
        return None

    def _extract_water_depth(self, run_result: AQWARunResult) -> float:
        """Return the depth given here, else the depth the runner recorded.

        Raises ValueError when neither is known; no default is assumed.
        """
        depth = self._water_depth
        if depth is None:
            depth = run_result.water_depth
        return require_water_depth(depth)
