"""
AQWA .LIS File Parser

Parses ANSYS AQWA hydrodynamic analysis output files to extract added mass
and damping coefficient matrices across frequencies.

Classes:
    AQWAParser: Main parser for AQWA .LIS files
    AQWADataExtractor: Extracts specific data sections from AQWA output
"""

import re
import numpy as np
import pandas as pd
from pathlib import Path
from typing import Dict, List, Tuple, Optional, Union
from dataclasses import dataclass
import warnings

from digitalmodel.common import validate

from .coefficients import CoefficientDatabase, FrequencyDependentMatrix, DOF_NAMES


@dataclass
class AQWASection:
    """Container for a parsed AQWA data section.

    Attributes:
        section_type: Type of section ('ADDED_MASS', 'DAMPING', etc.)
        frequency: Wave frequency in rad/s
        data: Extracted numerical data
        header_info: Additional header information
    """
    section_type: str
    frequency: float
    data: np.ndarray
    header_info: Dict[str, str]


class AQWADataExtractor:
    """Extracts specific data sections from AQWA output files."""

    # Regular expression patterns for AQWA output
    # A blank declaration still ends the preceding frequency block.
    FREQUENCY_PATTERN = re.compile(r'\bFREQUENCY\s*=\s*(.*)', re.IGNORECASE)
    ADDED_MASS_HEADER = re.compile(r'ADDED\s+MASS\s+MATRIX')
    DAMPING_HEADER = re.compile(r'DAMPING\s+MATRIX')

    @staticmethod
    def find_section_boundaries(lines, start_pattern, max_lines=50):
        """Skip leading separators and stop at the next block or separator."""
        for i, line in enumerate(lines):
            if start_pattern.search(line):
                end = min(i + max_lines, len(lines))
                started = False
                for j in range(i + 1, end):
                    text = lines[j].strip()
                    if any(p.search(text) for p in (AQWADataExtractor.FREQUENCY_PATTERN,
                           AQWADataExtractor.ADDED_MASS_HEADER, AQWADataExtractor.DAMPING_HEADER)):
                        return i, j
                    if not text or text.startswith("*"):
                        if started:
                            return i, j
                    else:
                        started = True
                return i, end
        return None

    @staticmethod
    def extract_matrix_from_lines(lines: List[str],
                                  start_idx: int,
                                  end_idx: int,
                                  matrix_size: int = 6) -> np.ndarray:
        """Extract numerical matrix from text lines.

        Args:
            lines: List of file lines
            start_idx: Start line index
            end_idx: End line index
            matrix_size: Expected matrix dimension

        Returns:
            Extracted matrix as numpy array
        """
        rows = {}
        for line in lines[start_idx:end_idx]:
            fields = line.split()
            if not fields or not fields[0].isdigit():
                continue
            index = int(fields[0])
            if index in rows or not 1 <= index <= matrix_size or len(fields) != matrix_size + 1:
                raise ValueError("Invalid AQWA matrix row")
            rows[index] = [float(x.upper().replace("D", "E")) for x in fields[1:]]
        if len(rows) != matrix_size or not np.isfinite(list(rows.values())).all():
            raise ValueError("Incomplete or nonfinite AQWA matrix")
        return np.array([rows[i] for i in sorted(rows)])

    @staticmethod
    def extract_frequency(lines: List[str], search_start: int = 0) -> Optional[float]:
        """Read a finite nonnegative rad/s declaration from a list of text lines.

        Search up to ten lines from a nonnegative integer offset. Return None
        only when there is no declaration. Accept decimal and E or D exponents.
        """
        start = validate.non_negative("search_start", search_start)
        if not start.is_integer() or not isinstance(lines, list):
            raise ValueError("Expected a list of lines and an integer search_start")
        for line in lines[int(start):int(start) + 10]:
            if not isinstance(line, str):
                raise ValueError("Expected AQWA text lines")
            match = AQWADataExtractor.FREQUENCY_PATTERN.search(line)
            if match:
                value = match.group(1).strip().upper().removesuffix("RAD/S").strip()
                if not re.fullmatch(r"[+-]?(?:\d+(?:\.\d*)?|\.\d+)(?:[ED][+-]?\d+)?", value):
                    raise ValueError(f"Missing or malformed AQWA frequency in {line.strip()!r}")
                return validate.non_negative("frequency", float(value.replace("D", "E")))
        return None


class AQWAParser:
    """Main parser for AQWA .LIS hydrodynamic output files.

    Supports extraction of:
    - Added mass matrices
    - Damping matrices
    - Frequency-dependent coefficients
    """

    def __init__(self, file_path: Union[str, Path]):
        """Initialize parser with AQWA .LIS file.

        Args:
            file_path: Path to AQWA .LIS output file
        """
        self.file_path = Path(file_path)
        self.lines: List[str] = []
        self.sections: List[AQWASection] = []

        if self.file_path.exists():
            self._load_file()
        else:
            raise FileNotFoundError(f"AQWA file not found: {file_path}")

    def _load_file(self):
        """Load file contents into memory."""
        with open(self.file_path, 'r', encoding='utf-8', errors='ignore') as f:
            self.lines = f.readlines()

    def parse(self) -> CoefficientDatabase:
        """Read finite 6-by-6 matrices keyed by nonnegative frequency in rad/s.

        Each frequency may have one added mass matrix and one damping matrix.
        """
        db = CoefficientDatabase()

        frequency = None
        extractor = AQWADataExtractor
        for i, line in enumerate(self.lines):
            if extractor.FREQUENCY_PATTERN.search(line):
                frequency = extractor.extract_frequency([line])
            if extractor.ADDED_MASS_HEADER.search(line):
                kind, records = "added_mass", db.added_mass_matrices
            elif extractor.DAMPING_HEADER.search(line):
                kind, records = "damping", db.damping_matrices
            else:
                continue
            if frequency is None:
                raise ValueError("AQWA matrix without a frequency")
            if frequency in records:
                raise ValueError(f"Duplicate AQWA {kind} matrix at {frequency} rad/s")
            header = extractor.ADDED_MASS_HEADER if kind == "added_mass" else extractor.DAMPING_HEADER
            _, end = extractor.find_section_boundaries(self.lines[i:i + 50], header)
            matrix = extractor.extract_matrix_from_lines(self.lines, i + 1, i + end)
            records[frequency] = FrequencyDependentMatrix(frequency, matrix, kind)

        db.frequencies = np.array(sorted(db.added_mass_matrices.keys() | db.damping_matrices.keys()))

        # Validate
        if len(db.added_mass_matrices) == 0:
            warnings.warn("No added mass matrices found in AQWA file")
        if len(db.damping_matrices) == 0:
            warnings.warn("No damping matrices found in AQWA file")

        return db

    def export_to_csv(self, output_dir: Union[str, Path]):
        """Parse AQWA file and export matrices to CSV.

        Args:
            output_dir: Directory to save CSV files
        """
        db = self.parse()
        db.export_to_csv(output_dir)

    def get_frequency_summary(self) -> pd.DataFrame:
        """Get summary of available frequencies.

        Returns:
            DataFrame with frequency information
        """
        db = self.parse()

        summary = {
            'Frequency (rad/s)': db.frequencies,
            'Period (s)': 2 * np.pi / db.frequencies,
            'Has Added Mass': [
                freq in db.added_mass_matrices for freq in db.frequencies
            ],
            'Has Damping': [
                freq in db.damping_matrices for freq in db.frequencies
            ]
        }

        return pd.DataFrame(summary)

    @staticmethod
    def batch_parse(aqwa_files: List[Union[str, Path]],
                   output_dir: Union[str, Path]) -> CoefficientDatabase:
        """Combine AQWA files with disjoint (matrix kind, frequency) keys.

        Args:
            aqwa_files: Nonempty list of paths to AQWA .LIS files.
            output_dir: Directory path for combined CSV output.

        Returns:
            Combined CoefficientDatabase
        """
        if not isinstance(aqwa_files, list) or not aqwa_files:
            raise ValueError("Expected a nonempty list of AQWA paths")
        output_dir = Path(output_dir)
        combined_db = CoefficientDatabase()

        for file_path in aqwa_files:
            parser = AQWAParser(file_path)
            db = parser.parse()

            for kind, target, incoming in (
                ("added_mass", combined_db.added_mass_matrices, db.added_mass_matrices),
                ("damping", combined_db.damping_matrices, db.damping_matrices),
            ):
                overlap = target.keys() & incoming.keys()
                if overlap:
                    raise ValueError(f"Duplicate AQWA {kind} matrix at {min(overlap)} rad/s")
                target.update(incoming)

        # Rebuild frequency array
        combined_db.frequencies = np.array(
            sorted(combined_db.added_mass_matrices.keys() | combined_db.damping_matrices.keys())
        )

        # Export combined data
        combined_db.export_to_csv(output_dir)

        return combined_db

    def validate_data_quality(self) -> Dict[str, any]:
        """Validate quality and consistency of parsed data.

        Returns:
            Dictionary with validation results
        """
        db = self.parse()

        results = {
            'n_frequencies': len(db.frequencies),
            'frequency_range': db.get_frequency_range(),
            'missing_added_mass': [],
            'missing_damping': [],
            'asymmetric_matrices': [],
            'negative_diagonals': []
        }

        # Check for missing data
        for freq in db.frequencies:
            if freq not in db.added_mass_matrices:
                results['missing_added_mass'].append(freq)
            if freq not in db.damping_matrices:
                results['missing_damping'].append(freq)

        # Check symmetry and positivity
        for freq, matrix_obj in db.added_mass_matrices.items():
            if not matrix_obj.is_symmetric(rtol=1e-3):
                results['asymmetric_matrices'].append(('added_mass', freq))

            diag = matrix_obj.get_diagonal()
            if np.any(diag < 0):
                results['negative_diagonals'].append(('added_mass', freq))

        for freq, matrix_obj in db.damping_matrices.items():
            if not matrix_obj.is_symmetric(rtol=1e-3):
                results['asymmetric_matrices'].append(('damping', freq))

            diag = matrix_obj.get_diagonal()
            if np.any(diag < 0):
                results['negative_diagonals'].append(('damping', freq))

        return results

    def __repr__(self) -> str:
        """String representation of parser."""
        return f"AQWAParser(file='{self.file_path.name}', lines={len(self.lines)})"
