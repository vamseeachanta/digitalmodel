"""
QTF (Quadratic Transfer Function) file parser.

Parser for second-order wave force coefficient files.
Supports both sum-frequency and difference-frequency QTF data.
"""

import re
from pathlib import Path
from typing import List, Optional

import numpy as np
from loguru import logger

from digitalmodel.common import validate

from .base import BaseParser
from ..core.exceptions import ParserError
from ..models import BEMSolverMetadata, QTFData, QTFType
from ..models.qtf_data import QTFComponent
from ..models.solver_metadata import BEMSolverType


class QTFParser(BaseParser):
    """Parser for QTF (second-order wave force) files.

    Parses QTF files containing quadratic transfer functions for
    second-order wave loads including:
    - Difference-frequency (slow-drift) forces
    - Sum-frequency (springing) forces

    Supports AQWA QTF format and similar text-based formats.
    """

    @property
    def supported_extensions(self) -> List[str]:
        """Supported file extensions."""
        return [".qtf", ".QTF"]

    @property
    def solver_name(self) -> str:
        """Solver name."""
        return "AQWA-QTF"

    def parse(self, file_path: Path | str) -> QTFData:
        """Parse QTF file and return QTFData.

        Args:
            file_path: Path to QTF file.

        Returns:
            QTFData containing all extracted QTF coefficients.

        Raises:
            ParserError: If file not found or parsing fails.
        """
        file_path = Path(file_path)
        self._validate_file_exists(file_path)

        logger.info(f"Parsing QTF file: {file_path}")

        try:
            with open(file_path, "r", encoding="utf-8", errors="ignore") as f:
                lines = f.readlines()
        except IOError as e:
            raise ParserError(
                f"Failed to read file: {e}",
                file_path=str(file_path),
            )

        if not lines:
            raise ParserError(
                "File is empty",
                file_path=str(file_path),
            )

        try:
            result = self._parse_qtf_content(lines, file_path)
        except ValueError as e:
            raise ParserError(
                f"Failed to parse QTF data: {e}",
                file_path=str(file_path),
            )

        # Create metadata
        self._metadata = BEMSolverMetadata(
            solver_type=BEMSolverType.AQWA,
            project_name=result.body_name,
            body_names=[result.body_name] if result.body_name else [],
        )

        logger.success(f"Successfully parsed QTF file: {file_path.name}")
        logger.info(f"  - QTF type: {result.qtf_type.value}")
        logger.info(f"  - {len(result.frequencies)} frequencies")
        logger.info(f"  - {len(result.headings)} headings")
        logger.info(f"  - {len(result.components)} components")

        return result

    def _parse_qtf_content(self, lines: List[str], file_path: Path) -> QTFData:
        """Parse a sum or difference QTF with finite headings and nonnegative frequencies.

        Optional axis counts are positive integers. Each must match the
        corresponding axis, including axes inferred from the other grid or DOFs.

        Args:
            lines: List of file lines.
            file_path: Source file path.

        Returns:
            QTFData with parsed content.
        """
        content = "".join(lines)

        # Determine QTF type from the header (text before the first DOF
        # block). AQ-06: the type must be stated; it is not defaulted.
        header = re.split(r"\bDOF\b", content, maxsplit=1, flags=re.IGNORECASE)[0]
        header = header.upper()
        is_sum = re.search(r"\bSUM\b", header) is not None
        is_diff = re.search(r"\bDIFF(?:ERENCE)?\b", header) is not None
        if is_sum and not is_diff:
            qtf_type = QTFType.SUM_FREQUENCY
        elif is_diff and not is_sum:
            qtf_type = QTFType.DIFFERENCE_FREQUENCY
        else:
            raise ValueError(
                "QTF type (SUM or DIFFERENCE frequency) is not stated unambiguously in the header"
            )

        # Extract structure/body name
        body_name = self._extract_body_name(content)

        # Extract frequencies
        frequencies_1 = self._extract_numbers(header, "FREQUENCIES1", "FREQ1")
        frequencies_2 = self._extract_numbers(header, "FREQUENCIES2", "FREQ2")

        # If only one frequency array found, use it for both
        has_freq1 = len(frequencies_1) > 0
        has_freq2 = len(frequencies_2) > 0

        if not has_freq1 and has_freq2:
            frequencies_1 = frequencies_2.copy()
        elif has_freq1 and not has_freq2:
            frequencies_2 = frequencies_1.copy()
        elif not has_freq1 and not has_freq2:
            # The singular word also starts titles such as FREQUENCY DOMAIN QTF.
            frequencies_1 = self._extract_numbers(
                header, "FREQ", r"FREQUENCY(?=[ \t]*(?:[=:+.\d-]|$))", "FREQUENCIES"
            )
            frequencies_2 = frequencies_1.copy()

        if len(frequencies_1) == 0:
            raise ValueError("Could not extract frequencies from QTF file")

        # Extract headings
        headings = self._extract_numbers(header, "HEADINGS?", "DIRECTIONS?")

        # Parse QTF components
        components = self._parse_components(
            lines, qtf_type, frequencies_1, frequencies_2, headings
        )

        observed = sorted({c.heading for c in components})
        if len(headings) and sorted(headings) != observed:
            raise ValueError("QTF headings disagree with component blocks")
        if len(headings) == 0:
            # AQ-06: headings come from the parsed blocks, never a 0 deg default.
            headings = np.array(observed)

        # A generic NFREQ applies to both grids. Check every declaration so
        # a repeated, contradictory count cannot override an earlier one.
        for label, axis in (
            (r"N(?:HEADING|DIRECTION)S?", headings),
            (r"NFREQ(?:UENC(?:Y|IES))?1?", frequencies_1),
            (r"NFREQ(?:UENC(?:Y|IES))?2?", frequencies_2),
        ):
            for record in re.finditer(rf"^[ \t]*({label})\b[ \t]*[=:]?(.*)$", header, re.M):
                token = record[2].strip()
                if not re.fullmatch(r"\+?\d+", token):
                    raise ValueError(f"Invalid QTF count for {record[1]}: {token!r}")
                count = validate.positive(record[1], int(token))
                if count != len(axis):
                    raise ValueError(f"QTF {record[1]} declares {token}, found {len(axis)}")

        return QTFData(
            qtf_type=qtf_type,
            body_name=body_name,
            components=components,
            frequencies=np.array(frequencies_1),
            headings=headings,
            metadata={"source_file": str(file_path)},
        )

    def _extract_body_name(self, content: str) -> str:
        """Extract structure/body name from content.

        Args:
            content: File content string.

        Returns:
            Body name or empty string.
        """
        patterns = [
            r"STRUCTURE\s*[=:]\s*(\S+)",
            r"BODY\s*[=:]\s*(\S+)",
            r"VESSEL\s*[=:]\s*(\S+)",
            r"NAME\s*[=:]\s*(\S+)",
        ]

        for pattern in patterns:
            match = re.search(pattern, content, re.IGNORECASE)
            if match:
                return match.group(1)

        return ""

    def _extract_numbers(self, content: str, *keywords: str) -> np.ndarray:
        """Read one labelled record of finite decimal or E/D-exponent numbers."""
        # Match labels at the start of a record, never inside a title such as
        # "DIFFERENCE FREQUENCY QTF". Consume whole continuation lines so a
        # bad suffix cannot be discarded as if it were a comment.
        number_start = r"[+-]?(?:[.\d]|NaN\b|Inf(?:inity)?\b)"
        pattern = re.compile(
            rf"^[ \t]*({'|'.join(keywords)})\b[ \t]*[=:]?"
            rf"([^\r\n]*(?:\r?\n[ \t]*{number_start}[^\r\n]*)*)",
            re.IGNORECASE | re.MULTILINE,
        )
        records = pattern.findall(content)
        if not records:
            return np.array([])
        if len(records) != 1 or not records[0][1].strip():
            raise ValueError(f"Expected one nonempty QTF {records[0][0]} record")
        label, fields = records[0]
        if not re.fullmatch(r"[\d.EeDd+\s-]+", fields):
            raise ValueError(f"Invalid QTF {label} numeric field")
        values = [float(x.upper().replace("D", "E")) for x in fields.split()]
        return validate.finite_values(f"QTF {label}", values)

    def _parse_components(
        self,
        lines: List[str],
        qtf_type: QTFType,
        frequencies_1: np.ndarray,
        frequencies_2: np.ndarray,
        headings: np.ndarray,
    ) -> List[QTFComponent]:
        """Parse integer DOFs 1–6 with finite headings and real coefficient pairs.

        Args:
            lines: File lines.
            qtf_type: Type of QTF.
            frequencies_1: First frequency array.
            frequencies_2: Second frequency array.
            headings: Heading array.

        Returns:
            List of QTFComponent objects.
        """
        components = []
        content = "".join(lines)

        frequencies_1 = validate.non_negative_values("QTF frequencies 1", frequencies_1)
        frequencies_2 = validate.non_negative_values("QTF frequencies 2", frequencies_2)
        headings = validate.finite_values("QTF headings", headings)
        if any(axis.ndim != 1 for axis in (frequencies_1, frequencies_2, headings)):
            raise ValueError("Expected one-dimensional QTF axes")
        n1, n2 = len(frequencies_1), len(frequencies_2)

        # Find all DOF/heading blocks
        dof_pattern = re.compile(
            r"\s*[=:]?\s*(\d+)(?=\s|\().*?"
            r"\bHEADING\s*[=:]?\s*([^\s]+).*?"
            r"REAL\s*[=:]?(.+?)"
            r"IMAG\s*[=:]?(.+?)",
            re.IGNORECASE | re.DOTALL,
        )

        for block in re.split(r"\bDOF\b", content, flags=re.IGNORECASE)[1:]:
            match = dof_pattern.fullmatch(block)
            if match is None:
                raise ValueError("Incomplete QTF block (DOF/HEADING/REAL/IMAG)")
            dof = int(validate.in_range("QTF DOF", int(match.group(1)), 1, 6))
            heading = validate.finite("QTF heading", float(match.group(2).upper().replace("D", "E")))
            real_text = match.group(3)
            imag_text = match.group(4)

            # Parse real and imaginary matrices
            real_matrix = self._parse_matrix(real_text, n1, n2)
            imag_matrix = self._parse_matrix(imag_text, n1, n2)

            if real_matrix is None or imag_matrix is None:
                # AQ-06: a block with the wrong value count is a parse error,
                # not a component to drop.
                raise ValueError(
                    f"QTF block DOF {dof} heading {heading}: REAL/IMAG value "
                    f"count does not match the {n1}x{n2} frequency grid"
                )

            # Convert to amplitude and phase
            complex_qtf = real_matrix + 1j * imag_matrix
            amplitude = np.abs(complex_qtf)
            phase = np.angle(complex_qtf)

            component = QTFComponent(
                dof=dof - 1,  # Convert to 0-based index
                heading=heading,
                qtf_type=qtf_type,
                frequencies_1=frequencies_1,
                frequencies_2=frequencies_2,
                amplitude=amplitude,
                phase=phase,
            )
            components.append(component)

        # AQ-06: no parsed QTF block is a parse failure; zero-filled
        # placeholder components are not substituted.
        if not components:
            raise ValueError("No QTF matrix block (DOF/HEADING/REAL/IMAG) could be parsed")

        return components

    def _parse_matrix(
        self, text: str, n_rows: int, n_cols: int
    ) -> Optional[np.ndarray]:
        """Read finite real tokens for a positive integer row and column count.

        Only whole decoration lines and the QTF footer are outside the matrix.
        A missing entry or malformed token must never shift the remaining cells.
        """
        rows = validate.positive("QTF rows", n_rows)
        cols = validate.positive("QTF columns", n_cols)
        if not rows.is_integer() or not cols.is_integer():
            raise ValueError("QTF dimensions must be integers")
        values = []
        for line in text.splitlines():
            line = line.strip().upper()
            if line == "END OF QTF DATA" or re.fullmatch(r"-{3,}|={3,}", line):
                continue
            values.extend(float(token.replace("D", "E")) for token in line.split())
        if len(values) != int(rows) * int(cols):
            return None
        return validate.finite_values("QTF matrix", values).reshape(int(rows), int(cols))
