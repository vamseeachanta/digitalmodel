#!/usr/bin/env python3
"""
AQWA Results Converter

Reads AQWA analysis outputs (.LIS files, result files) and converts to
unified diffraction output schema.
"""

import numpy as np
from pathlib import Path
from typing import Dict, List, Tuple, Optional
from datetime import datetime
from loguru import logger

from digitalmodel.hydrodynamics.diffraction.output_schemas import (
    DiffractionResults, RAOSet, AddedMassSet, DampingSet,
    RAOComponent, HydrodynamicMatrix,
    FrequencyData, HeadingData, DOF, require_water_depth
)
from digitalmodel.hydrodynamics.diffraction.aqwa_deck_check import (
    describe as describe_deck_check,
    find_companion_deck,
    parse_listing_with_deck,
)


def _check_frequencies(values, label: str) -> int:
    """Return the number of frequencies; raise unless finite and positive."""
    values = np.asarray(values, dtype=float)
    if values.ndim != 1 or not values.size or not np.all(np.isfinite(values) & (values > 0)):
        raise ValueError(f"{label} frequencies must be finite and positive")
    return values.size


def _check_rao_data(data: Dict) -> None:
    """Raise unless all six RAO components fill the stated grid (D1-16)."""
    n_freqs = _check_frequencies(data["frequencies"], "RAO")
    headings = np.asarray(data["headings"], dtype=float)
    if headings.ndim != 1 or not headings.size or not np.all(np.isfinite(headings)):
        raise ValueError("RAO headings must be finite")
    for dof in DOF:
        name = dof.name.lower()
        if name not in data:
            raise ValueError(f"RAO data lacks the {name} component")
        for part in ("magnitude", "phase"):
            values = np.asarray(data[name][part], dtype=float)
            if values.shape != (n_freqs, headings.size) or not np.all(np.isfinite(values)):
                raise ValueError(
                    f"RAO {name} {part} must be finite with shape "
                    f"{(n_freqs, headings.size)}, got shape {values.shape}"
                )


def _check_matrix_data(data: Dict, label: str) -> None:
    """Raise unless there is one finite 6x6 matrix per frequency (D1-16)."""
    n_freqs = _check_frequencies(data["frequencies"], label)
    matrices = data["matrices"]
    if len(matrices) != n_freqs:
        raise ValueError(
            f"{len(matrices)} {label} matrices for {n_freqs} frequencies"
        )
    for matrix in matrices:
        values = np.asarray(matrix, dtype=float)
        if values.shape != (6, 6) or not np.all(np.isfinite(values)):
            raise ValueError(f"each {label} matrix must be finite and 6x6")


class AQWAConverter:
    """Convert AQWA results to unified schema"""

    def __init__(
        self,
        analysis_folder: Path,
        vessel_name: str,
        dat_file: Optional[Path] = None,
        structure: int = 1,
        lis_file: Optional[Path] = None,
        find_deck: bool = False,
        run_deck: Optional[Path] = None,
    ):
        """
        Initialize AQWA converter

        Args:
            analysis_folder: Path to AQWA analysis folder
            vessel_name: Name of vessel/structure
            dat_file: Optional .DAT input deck of the same run. When given,
                every listing parse must match its Deck 6 frequencies and
                directions for ``structure``.
            structure: Deck 6 ``FDRn`` structure number.
            lis_file: Explicit .LIS file to parse. When given, no folder
                search is performed and the file must exist.
            find_deck: When no ``dat_file`` is given, look for the ``.dat``
                deck beside the listing with the same stem and compare the
                listing with it. Decks this cannot compare (several
                structures, external database grids) and listings with no
                deck are reported in ``deck_check`` and in the result notes
                as not checked against the deck; a mismatch raises.
            run_deck: The run's own ``.dat`` deck, compared under the same
                rules as a deck that ``find_deck`` finds. Ignored when
                ``dat_file`` is given.
        """
        self.analysis_folder = Path(analysis_folder)
        self.vessel_name = vessel_name
        self.dat_file = Path(dat_file) if dat_file is not None else None
        self.structure = structure
        self.find_deck = find_deck
        self.run_deck = Path(run_deck) if run_deck is not None else None
        self.deck_check: Optional[Dict] = None
        self._parsed: Optional[Dict] = None

        if lis_file is not None:
            lis_file = Path(lis_file)
            if not lis_file.is_file():
                raise FileNotFoundError(f"AQWA .LIS file not found: {lis_file}")
            self.lis_file = lis_file
            logger.info(f"Using AQWA .LIS file: {self.lis_file}")
            return

        # AQWA output file patterns - try multiple possible filenames
        possible_files = [
            self.analysis_folder / f"{vessel_name}.LIS",
            self.analysis_folder / f"{vessel_name.upper()}.LIS",
            self.analysis_folder / f"{vessel_name.lower()}.LIS",
        ]

        # Find first .LIS file that exists, or use first .LIS file in folder
        self.lis_file = None
        for file_path in possible_files:
            if file_path.exists():
                self.lis_file = file_path
                break

        # If no exact match, find any .LIS file in the folder
        if self.lis_file is None:
            lis_files = sorted(self.analysis_folder.glob("*.LIS"))
            if len(lis_files) > 1:
                # D1-04: glob order is arbitrary; a stale listing could be
                # parsed in place of the current one.
                raise ValueError(
                    f"Ambiguous AQWA output in {self.analysis_folder}: "
                    f"{len(lis_files)} .LIS files and none named after "
                    f"vessel '{vessel_name}': {[f.name for f in lis_files]}"
                )
            if lis_files:
                self.lis_file = lis_files[0]
                logger.warning(f"Using first .LIS file found: {self.lis_file.name}")
            else:
                raise FileNotFoundError(f"No .LIS file found in {self.analysis_folder}")

        logger.info(f"Using AQWA .LIS file: {self.lis_file}")

    def convert_to_unified_schema(
        self,
        water_depth: float,
        rao_data: Optional[Dict] = None,
        added_mass_data: Optional[Dict] = None,
        damping_data: Optional[Dict] = None
    ) -> DiffractionResults:
        """
        Convert AQWA results to unified diffraction schema

        Args:
            water_depth: Water depth in meters
            rao_data: Pre-extracted RAO data (if available)
            added_mass_data: Pre-extracted added mass data
            damping_data: Pre-extracted damping data

        Returns:
            Unified diffraction results
        """

        water_depth = require_water_depth(water_depth)

        # Extract data if not provided
        if rao_data is None:
            rao_data = self._extract_rao_data()

        if added_mass_data is None:
            added_mass_data = self._extract_added_mass_data()

        if damping_data is None:
            damping_data = self._extract_damping_data()

        _check_rao_data(rao_data)
        _check_matrix_data(added_mass_data, "added mass")
        _check_matrix_data(damping_data, "damping")

        # Build unified schemas
        raos = self._build_rao_set(rao_data, water_depth)
        added_mass = self._build_added_mass_set(added_mass_data, water_depth)
        damping = self._build_damping_set(damping_data, water_depth)

        notes = (
            "Converted from AQWA analysis results. The sign of the sway-roll "
            "terms M24/M42 of added mass and damping is reversed; this is an "
            "empirical match to a barge benchmark, not a validated convention."
        )
        if self.deck_check is not None:
            notes += " " + describe_deck_check(self.deck_check) + "."

        # Create complete results
        results = DiffractionResults(
            vessel_name=self.vessel_name,
            analysis_tool="AQWA",
            water_depth=water_depth,
            raos=raos,
            added_mass=added_mass,
            damping=damping,
            created_date=datetime.now().strftime("%Y-%m-%d %H:%M:%S"),
            analysis_date=self._get_analysis_date(),
            source_files=[str(self.lis_file)]
            + ([self.deck_check["deck"]] if self.deck_check and self.deck_check["deck"] else []),
            notes=notes,
            phase_convention="orcina_lag",
            unit_system="SI",
        )

        return results

    def _parse(self) -> Dict:
        """Parse the listing once, against the deck when one is known."""
        if self._parsed is None:
            if self.dat_file is not None:
                parsed = parse_listing_with_deck(
                    self.lis_file, self.dat_file, structure=self.structure, strict=True)
            elif self.run_deck is not None:
                parsed = parse_listing_with_deck(
                    self.lis_file, self.run_deck, structure=self.structure)
            elif self.find_deck:
                parsed = parse_listing_with_deck(
                    self.lis_file, find_companion_deck(self.lis_file),
                    structure=self.structure)
            else:
                parsed = parse_listing_with_deck(self.lis_file, None)
            self.deck_check = parsed.pop("deck_check")
            self._parsed = parsed
        return self._parsed

    def _extract_rao_data(self) -> Dict:
        """
        Extract RAO data from AQWA .LIS file

        Returns:
            Dictionary with RAO data structure:
            {
                'frequencies': ndarray,
                'headings': ndarray,
                'surge': {'magnitude': ndarray, 'phase': ndarray},
                'sway': ...,
                ...
            }
        """
        logger.info(f"Extracting RAO data from: {self.lis_file}")

        # Parse the .LIS file
        parsed_data = self._parse()

        frequencies = np.array(parsed_data['frequencies'])
        headings = np.array(parsed_data['headings'])
        raos = parsed_data['raos']

        # Organize RAO data into 2D arrays: [freq_idx, heading_idx]
        n_freqs = len(frequencies)
        n_headings = len(headings)

        # Initialize arrays for each DOF
        dof_data = {
            'surge': {'magnitude': np.zeros((n_freqs, n_headings)), 'phase': np.zeros((n_freqs, n_headings))},
            'sway': {'magnitude': np.zeros((n_freqs, n_headings)), 'phase': np.zeros((n_freqs, n_headings))},
            'heave': {'magnitude': np.zeros((n_freqs, n_headings)), 'phase': np.zeros((n_freqs, n_headings))},
            'roll': {'magnitude': np.zeros((n_freqs, n_headings)), 'phase': np.zeros((n_freqs, n_headings))},
            'pitch': {'magnitude': np.zeros((n_freqs, n_headings)), 'phase': np.zeros((n_freqs, n_headings))},
            'yaw': {'magnitude': np.zeros((n_freqs, n_headings)), 'phase': np.zeros((n_freqs, n_headings))},
        }

        # Fill in the data from parsed RAOs
        filled = np.zeros((n_freqs, n_headings), dtype=bool)
        for (freq, heading), rao_values in raos.items():
            # Find indices
            freq_idx = np.where(np.isclose(frequencies, freq))[0]
            heading_idx = np.where(np.isclose(headings, heading))[0]

            if len(freq_idx) > 0 and len(heading_idx) > 0:
                fi = freq_idx[0]
                hi = heading_idx[0]
                filled[fi, hi] = True

                # Fill in each DOF
                for dof_name in dof_data.keys():
                    amp, phase = rao_values[dof_name]
                    dof_data[dof_name]['magnitude'][fi, hi] = amp
                    dof_data[dof_name]['phase'][fi, hi] = phase

        if not filled.all():
            fi, hi = np.argwhere(~filled)[0]
            raise ValueError(
                f"{int((~filled).sum())} RAO grid points are missing in "
                f"{self.lis_file}; the first is {frequencies[fi]:.4f} rad/s, "
                f"{headings[hi]:g} deg"
            )

        rao_data = {
            'frequencies': frequencies,
            'headings': headings,
            **dof_data
        }

        logger.success(f"Extracted RAO data: {n_freqs} frequencies x {n_headings} headings")

        return rao_data

    def _extract_added_mass_data(self) -> Dict:
        """
        Extract added mass matrices from AQWA results

        Returns:
            Dictionary with structure:
            {
                'frequencies': ndarray,
                'matrices': List of 6x6 ndarrays
            }
        """
        logger.info(f"Extracting added mass data from AQWA .LIS file")

        # Parse the .LIS file
        parsed_data = self._parse()

        frequencies = np.array(parsed_data['frequencies'])
        added_mass_matrices = parsed_data['added_mass']

        # Convert dictionary to sorted list of matrices
        matrices = []
        for freq in frequencies:
            if freq in added_mass_matrices:
                matrices.append(added_mass_matrices[freq])
            else:
                raise ValueError(
                    f"Added mass matrix missing for frequency {freq:.3f} rad/s"
                )

        added_mass_data = {
            'frequencies': frequencies,
            'matrices': matrices
        }

        logger.success(f"Extracted {len(matrices)} added mass matrices")

        return added_mass_data

    def _extract_damping_data(self) -> Dict:
        """
        Extract damping matrices from AQWA results

        Returns:
            Dictionary with damping matrix data
        """
        logger.info(f"Extracting damping data from AQWA .LIS file")

        # Parse the .LIS file
        parsed_data = self._parse()

        frequencies = np.array(parsed_data['frequencies'])
        damping_matrices = parsed_data['damping']

        # Convert dictionary to sorted list of matrices
        matrices = []
        for freq in frequencies:
            if freq in damping_matrices:
                matrices.append(damping_matrices[freq])
            else:
                raise ValueError(
                    f"Damping matrix missing for frequency {freq:.3f} rad/s"
                )

        damping_data = {
            'frequencies': frequencies,
            'matrices': matrices
        }

        logger.success(f"Extracted {len(matrices)} damping matrices")

        return damping_data

    def _build_rao_set(self, rao_data: Dict, water_depth: float) -> RAOSet:
        """Build RAOSet from extracted data"""

        frequencies = FrequencyData(
            values=rao_data['frequencies'],
            periods=2.0 * np.pi / rao_data['frequencies'],
            count=len(rao_data['frequencies']),
            min_freq=0.0,
            max_freq=0.0
        )

        headings = HeadingData(
            values=rao_data['headings'],
            count=len(rao_data['headings']),
            min_heading=0.0,
            max_heading=0.0
        )

        # Create RAO components for each DOF
        dof_components = {}

        for dof in DOF:
            dof_name = dof.name.lower()
            if dof_name in rao_data:
                # Normalize from ISO 6954 (phase lead: A*cos(wt+phi))
                # to Orcina convention (phase lag: A*cos(wt-phi))
                # Fix: phi_Orcina = -phi_ISO
                normalized_phase = -rao_data[dof_name]['phase']
                component = RAOComponent(
                    dof=dof,
                    magnitude=rao_data[dof_name]['magnitude'],
                    phase=normalized_phase,
                    frequencies=frequencies,
                    headings=headings,
                    unit=""  # Will be set by __post_init__
                )
                dof_components[dof_name] = component

        rao_set = RAOSet(
            vessel_name=self.vessel_name,
            analysis_tool="AQWA",
            water_depth=water_depth,
            surge=dof_components.get('surge'),
            sway=dof_components.get('sway'),
            heave=dof_components.get('heave'),
            roll=dof_components.get('roll'),
            pitch=dof_components.get('pitch'),
            yaw=dof_components.get('yaw'),
            created_date=datetime.now().strftime("%Y-%m-%d %H:%M:%S"),
            source_file=str(self.lis_file)
        )

        return rao_set

    def _build_added_mass_set(self, am_data: Dict, water_depth: float) -> AddedMassSet:
        """Build AddedMassSet from extracted data"""

        frequencies = FrequencyData(
            values=am_data['frequencies'],
            periods=2.0 * np.pi / am_data['frequencies'],
            count=len(am_data['frequencies']),
            min_freq=0.0,
            max_freq=0.0
        )

        matrices = []
        for freq, matrix_data in zip(am_data['frequencies'], am_data['matrices']):
            # Negate Sway-Roll coupling (M24/M42) to match OrcaWave convention.
            # Empirically determined from barge benchmark data: AQWA produces
            # negative M24 values where OrcaWave produces positive.
            # Only M24/M42 is corrected — other roll-coupling terms (M14, M34,
            # M46) are near-zero for the barge geometry and cannot be verified.
            # TODO: Validate against AQWA Theory Manual Section 4.3.
            corrected = matrix_data.copy()
            corrected[1, 3] = -corrected[1, 3]  # M24 (Sway-Roll)
            corrected[3, 1] = -corrected[3, 1]  # M42 (Roll-Sway)
            matrix = HydrodynamicMatrix(
                matrix=corrected,
                frequency=freq,
                matrix_type="added_mass",
                units=self._get_added_mass_units(),
                source="solver",
            )
            matrices.append(matrix)

        am_set = AddedMassSet(
            vessel_name=self.vessel_name,
            analysis_tool="AQWA",
            water_depth=water_depth,
            matrices=matrices,
            frequencies=frequencies,
            created_date=datetime.now().strftime("%Y-%m-%d %H:%M:%S"),
            source_file=str(self.lis_file)
        )

        return am_set

    def _build_damping_set(self, damp_data: Dict, water_depth: float) -> DampingSet:
        """Build DampingSet from extracted data"""

        frequencies = FrequencyData(
            values=damp_data['frequencies'],
            periods=2.0 * np.pi / damp_data['frequencies'],
            count=len(damp_data['frequencies']),
            min_freq=0.0,
            max_freq=0.0
        )

        matrices = []
        for freq, matrix_data in zip(damp_data['frequencies'], damp_data['matrices']):
            # Negate Sway-Roll coupling (M24/M42) — same convention fix as
            # added mass. See _build_added_mass_set docstring for rationale.
            corrected = matrix_data.copy()
            corrected[1, 3] = -corrected[1, 3]  # M24 (Sway-Roll)
            corrected[3, 1] = -corrected[3, 1]  # M42 (Roll-Sway)
            matrix = HydrodynamicMatrix(
                matrix=corrected,
                frequency=freq,
                matrix_type="damping",
                units=self._get_damping_units(),
                source="solver",
            )
            matrices.append(matrix)

        damp_set = DampingSet(
            vessel_name=self.vessel_name,
            analysis_tool="AQWA",
            water_depth=water_depth,
            matrices=matrices,
            frequencies=frequencies,
            created_date=datetime.now().strftime("%Y-%m-%d %H:%M:%S"),
            source_file=str(self.lis_file)
        )

        return damp_set

    def _get_analysis_date(self) -> Optional[str]:
        """Extract analysis date from AQWA files if available"""
        # TODO: Parse from .LIS file header
        return None

    @staticmethod
    def _get_added_mass_units() -> Dict[str, str]:
        """Get added mass unit dictionary"""
        return {
            'linear-linear': 'kg',
            'linear-angular': 'kg.m',
            'angular-angular': 'kg.m^2'
        }

    @staticmethod
    def _get_damping_units() -> Dict[str, str]:
        """Get damping unit dictionary"""
        return {
            'linear-linear': 'N.s/m',
            'linear-angular': 'N.s or N.m.s/rad',
            'angular-angular': 'N.m.s/rad'
        }


# Convenience function for quick conversion

def convert_aqwa_results(
    analysis_folder: str,
    vessel_name: str,
    water_depth: float,
    output_folder: str
) -> Path:
    """
    Convert AQWA results and export to OrcaFlex format

    Args:
        analysis_folder: Path to AQWA analysis folder
        vessel_name: Vessel name
        water_depth: Water depth in meters
        output_folder: Output directory for OrcaFlex files

    Returns:
        Path to output directory
    """
    from digitalmodel.hydrodynamics.diffraction.orcaflex_exporter import OrcaFlexExporter

    # Convert to unified schema
    converter = AQWAConverter(Path(analysis_folder), vessel_name)
    results = converter.convert_to_unified_schema(water_depth)

    # Export to OrcaFlex format
    exporter = OrcaFlexExporter(results, Path(output_folder))
    outputs = exporter.export_all()

    print(f"\nConversion complete!")
    print(f"Output files in: {output_folder}")
    for output_type, output_path in outputs.items():
        print(f"  - {output_type}: {output_path.name}")

    return Path(output_folder)
