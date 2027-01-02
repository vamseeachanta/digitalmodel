#!/usr/bin/env python3
# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""
AQWA .LIS File Parser

ABOUTME: Specialized parser for extracting hydrodynamic data from AQWA .LIS output files.

This module provides functions to parse AQWA .LIS files and extract:
- RAO (Response Amplitude Operator) data
- Added mass matrices
- Damping matrices
- Frequency and heading information

Version: 1.0.0
Status: Production
"""

from pathlib import Path
from typing import Dict, List, Optional, Sequence, Tuple
import re
import numpy as np
from loguru import logger


def _check_period(period: float, frequency: float) -> None:
    """Allow half a printed place in both T (0.01 s) and omega (0.001 rad/s)."""
    if not (period > 0 and frequency > 0 and
            (period - 0.005) * (frequency - 0.0005) <= 2 * np.pi
            <= (period + 0.005) * (frequency + 0.0005)):
        raise ValueError(f"Inconsistent period {period} s at {frequency} rad/s")


class AQWALISParser:
    """
    Parser for AQWA .LIS files.

    Extracts hydrodynamic coefficients from AQWA diffraction analysis output.
    """

    def __init__(self, lis_file_path: Path):
        """
        Initialize parser with .LIS file path.

        Args:
            lis_file_path: Path to AQWA .LIS file
        """
        self.lis_file = Path(lis_file_path)
        if not self.lis_file.exists():
            raise FileNotFoundError(f"LIS file not found: {self.lis_file.as_posix()}")

        # Read entire file content
        with open(self.lis_file, 'r', encoding='utf-8', errors='ignore') as f:
            self.content = f.read()

        logger.info(f"Loaded AQWA .LIS file: {self.lis_file.name} ({len(self.content)} characters)")

    def find_section(self, section_marker: str) -> Optional[int]:
        """
        Find the starting position of a section in the file.

        Args:
            section_marker: String pattern to search for

        Returns:
            Position in content string, or None if not found
        """
        pos = self.content.find(section_marker)
        if pos == -1:
            logger.warning(f"Section not found: {section_marker}")
            return None
        return pos

    def extract_frequencies_and_periods(self) -> Tuple[List[float], List[float]]:
        """
        Extract wave frequencies and periods from the file.

        Returns:
            Tuple of (frequencies in rad/s, periods in seconds)
        """
        # Find the added mass table section
        section_marker = "ADDED MASS-VARIATION WITH WAVE PERIOD/FREQUENCY"
        pos = self.find_section(section_marker)

        if pos is None:
            raise ValueError("Could not find added mass frequency table")

        # Walk the table row by row rather than reading a fixed-size window.
        # A window sized for a typical grid truncates a longer one, and reports
        # the result as a short grid rather than as a failure.
        # AQWA format: " 22.00   0.286  2.33E+06  2.93E+07..." — period,
        # frequency, then twelve values in scientific notation. Requiring six of
        # those is what distinguishes a data row from a header.
        pattern = r'^\s*([\d.]+)\s+([\d.]+)\s+([+-]?[\d.]+[Ee][+-]?\d+)\s+([+-]?[\d.]+[Ee][+-]?\d+)\s+([+-]?[\d.]+[Ee][+-]?\d+)\s+([+-]?[\d.]+[Ee][+-]?\d+)\s+([+-]?[\d.]+[Ee][+-]?\d+)\s+([+-]?[\d.]+[Ee][+-]?\d+)'
        row = re.compile(pattern)

        periods = []
        frequencies = []
        for line in self._table_span(section_marker).splitlines():
            match = row.match(line)
            if match is None:
                continue

            period = float(match.group(1))
            freq = float(match.group(2))

            # Keep a sanity filter, but one wide enough not to discard physical
            # values. The previous bounds excluded exactly 0.100 rad/s, a common
            # choice for the lowest frequency, and any period beyond 100 s.
            if not (0.0 < freq <= 100.0 and 0.0 < period <= 100000.0):
                continue
            if freq not in frequencies:
                periods.append(period)
                frequencies.append(freq)

        if not frequencies:
            raise ValueError("No valid frequency data found in added mass table")

        logger.info(f"Extracted {len(frequencies)} frequencies from {frequencies[0]:.3f} to {frequencies[-1]:.3f} rad/s")

        return frequencies, periods

    def extract_headings(self) -> List[float]:
        """
        Extract wave headings from RAO table.

        Returns:
            List of headings in degrees
        """
        # Use the same displacement rows and numeric interpretation as parse_all.
        # A heading may first occur on any page or in a later displacement table.
        headings = sorted({heading for _, heading in self.parse_rao_table()})

        logger.info(f"Extracted {len(headings)} headings from {headings[0]:.1f}° to {headings[-1]:.1f}°")

        return headings

    #: A coefficient table ends where the next one begins. Bounding it that way
    #: is structural; the previous 2,000-character window held about twelve
    #: rows and silently dropped the rest, so a 43-frequency run returned ten
    #: matrices and the converter padded the difference with zeros.
    _TABLE_END_MARKERS = (
        "-VARIATION WITH WAVE PERIOD/FREQUENCY",
        "-VARIATION WITH WAVE DIRECTION",
        "H Y D R O D Y N A M I C",
        "S T A B I L I T Y",
        "M O O R I N G",
    )

    def _table_span(self, marker: str, pos: Optional[int] = None) -> str:
        """Return a table span, retaining matching coefficient page titles."""
        if pos is None:
            pos = self.find_section(marker)
        if pos is None:
            return ""
        rest = self.content[pos:]
        # Skip this table's own header before looking for the next boundary.
        head = rest.find("\n")
        if head < 0:
            return rest
        coefficient_table = marker in (
            "ADDED MASS-VARIATION WITH WAVE PERIOD/FREQUENCY",
            "DAMPING-VARIATION WITH WAVE PERIOD/FREQUENCY",
        )
        offset = head
        page_boundary = None
        for line in rest[head:].splitlines(keepends=True):
            stripped = line.strip()
            if coefficient_table and stripped.removeprefix("1").lstrip() == marker:
                page_boundary = None
            elif page_boundary is not None:
                # A banner is a page header only if the next nonblank,
                # non-page-number line repeats this coefficient table's title.
                if stripped and not stripped.isdigit():
                    break
            elif any(end in line for end in self._TABLE_END_MARKERS):
                if coefficient_table and "H Y D R O D Y N A M I C" in line:
                    page_boundary = offset
                else:
                    return rest[:offset]
            offset += len(line)
        return rest if page_boundary is None else rest[:page_boundary]

    def parse_added_mass_table(self) -> Dict[float, np.ndarray]:
        """
        Parse added mass table from .LIS file.

        Returns:
            Dictionary mapping frequency (rad/s) to 6x6 added mass matrix
        """
        # Find the added mass table
        section_marker = "ADDED MASS-VARIATION WITH WAVE PERIOD/FREQUENCY"
        pos = self.find_section(section_marker)

        if pos is None:
            raise ValueError("Could not find added mass table")

        table_text = self._table_span(section_marker)

        # Pattern for data rows: period, freq, then 12 matrix values in scientific notation
        # Format: " 62.83   0.100  1.95E+06  2.60E+07  1.80E+08..."
        # Must contain 'E' to distinguish from divider lines
        pattern = r'^\s+([\d.]+)\s+([\d.]+)\s+([\d.E+-]+)\s+([\d.E+-]+)\s+([\d.E+-]+)\s+([\d.E+-]+)\s+([\d.E+-]+)\s+([\d.E+-]+)\s+([\d.E+-]+)\s+([\d.E+-]+)\s+([\d.E+-]+)\s+([\d.E+-]+)\s+([\d.E+-]+)\s+([\d.E+-]+)'

        added_mass_dict = {}

        for match in re.finditer(pattern, table_text, re.MULTILINE):
            # Check if line contains scientific notation (E format)
            line = match.group(0)
            if 'E' not in line.upper():
                continue

            freq = float(match.group(2))
            _check_period(float(match.group(1)), freq)

            # Extract 12 coefficients: M11, M22, M33, M44, M55, M66, M13, M15, M24, M26, M35, M46
            coeffs = [float(match.group(i)) for i in range(3, 15)]

            # Build 6x6 symmetric matrix
            matrix = np.zeros((6, 6))

            # Diagonal and selected off-diagonal terms
            matrix[0, 0] = coeffs[0]   # M11
            matrix[1, 1] = coeffs[1]   # M22
            matrix[2, 2] = coeffs[2]   # M33
            matrix[3, 3] = coeffs[3]   # M44
            matrix[4, 4] = coeffs[4]   # M55
            matrix[5, 5] = coeffs[5]   # M66

            # Off-diagonal coupling terms
            matrix[0, 2] = matrix[2, 0] = coeffs[6]   # M13
            matrix[0, 4] = matrix[4, 0] = coeffs[7]   # M15
            matrix[1, 3] = matrix[3, 1] = coeffs[8]   # M24
            matrix[1, 5] = matrix[5, 1] = coeffs[9]   # M26
            matrix[2, 4] = matrix[4, 2] = coeffs[10]  # M35
            matrix[3, 5] = matrix[5, 3] = coeffs[11]  # M46

            added_mass_dict[freq] = matrix

        if not added_mass_dict:
            raise ValueError("No valid added mass data found")

        logger.info(f"Parsed added mass matrices for {len(added_mass_dict)} frequencies")

        return added_mass_dict

    def parse_damping_table(self) -> Dict[float, np.ndarray]:
        """
        Parse damping table from .LIS file.

        Returns:
            Dictionary mapping frequency (rad/s) to 6x6 damping matrix
        """
        # Find the damping table
        section_marker = "DAMPING-VARIATION WITH WAVE PERIOD/FREQUENCY"
        pos = self.find_section(section_marker)

        if pos is None:
            raise ValueError("Could not find damping table")

        table_text = self._table_span(section_marker)

        # Same pattern as added mass - must contain scientific notation
        pattern = r'^\s+([\d.]+)\s+([\d.]+)\s+([\d.E+-]+)\s+([\d.E+-]+)\s+([\d.E+-]+)\s+([\d.E+-]+)\s+([\d.E+-]+)\s+([\d.E+-]+)\s+([\d.E+-]+)\s+([\d.E+-]+)\s+([\d.E+-]+)\s+([\d.E+-]+)\s+([\d.E+-]+)\s+([\d.E+-]+)'

        damping_dict = {}

        for match in re.finditer(pattern, table_text, re.MULTILINE):
            # Check if line contains scientific notation (E format)
            line = match.group(0)
            if 'E' not in line.upper():
                continue

            freq = float(match.group(2))
            _check_period(float(match.group(1)), freq)

            # Extract 12 coefficients: C11, C22, C33, C44, C55, C66, C13, C15, C24, C26, C35, C46
            coeffs = [float(match.group(i)) for i in range(3, 15)]

            # Build 6x6 symmetric matrix
            matrix = np.zeros((6, 6))

            # Diagonal and selected off-diagonal terms
            matrix[0, 0] = coeffs[0]   # C11
            matrix[1, 1] = coeffs[1]   # C22
            matrix[2, 2] = coeffs[2]   # C33
            matrix[3, 3] = coeffs[3]   # C44
            matrix[4, 4] = coeffs[4]   # C55
            matrix[5, 5] = coeffs[5]   # C66

            # Off-diagonal coupling terms
            matrix[0, 2] = matrix[2, 0] = coeffs[6]   # C13
            matrix[0, 4] = matrix[4, 0] = coeffs[7]   # C15
            matrix[1, 3] = matrix[3, 1] = coeffs[8]   # C24
            matrix[1, 5] = matrix[5, 1] = coeffs[9]   # C26
            matrix[2, 4] = matrix[4, 2] = coeffs[10]  # C35
            matrix[3, 5] = matrix[5, 3] = coeffs[11]  # C46

            damping_dict[freq] = matrix

        if not damping_dict:
            raise ValueError("No valid damping data found")

        logger.info(f"Parsed damping matrices for {len(damping_dict)} frequencies")

        return damping_dict

    def parse_rao_table(self) -> Dict[Tuple[float, float], Dict[str, Tuple[float, float]]]:
        """
        Parse RAO table from .LIS file.

        Returns:
            Dictionary mapping (frequency, heading) to DOF data
            DOF data is dict: {'surge': (amp, phase), 'sway': (amp, phase), ...}
        """
        # Find ALL DISPLACEMENT RAO sections (NOT velocity or acceleration!)
        # AQWA .LIS files contain 3 types:
        # - "R.A.O.S-VARIATION..." (displacement - what we want!)
        # - "VEL R.A.O.S-VARIATION..." (velocity)
        # - "ACC R.A.O.S-VARIATION..." (acceleration)

        # Classify the title on its own line, including the optional print-page
        # control digit. Text on a preceding page must not classify this table.
        section_marker = "R.A.O.S-VARIATION WITH WAVE PERIOD/FREQUENCY"
        # The print control digit follows the listing format; it is not a
        # table-length or frequency limit (see the extent probes for #2107).
        title = re.compile(r'^[^\S\n]*1?[^\S\n]*' + re.escape(section_marker), re.MULTILINE)
        positions = [match.start() for match in title.finditer(self.content)]

        if not positions:
            raise ValueError("Could not find any displacement RAO tables")

        logger.info(f"Found {len(positions)} displacement RAO table sections in .LIS file")

        # Structural boundaries include coefficient tables and major sections,
        # as well as all RAO types. Blank lines and page headers are retained.
        # Repeated displacement titles continue the current heading below.
        table_text = "\n".join(self._table_span(section_marker, pos) for pos in positions)

        # Pattern for RAO data rows
        # AQWA format: Direction is only listed once per heading group!
        # First row: "  22.00   0.286   -180.00    0.8926  -90.20..."
        # Next rows: "  19.00   0.331              0.8277  -90.29..." (no direction!)

        # Pattern for row WITH direction
        pattern_with_dir = r'\s+([\d.]+)\s+([\d.]+)\s+([-\d.]+)\s+' + \
                           r'([\d.]+)\s+([-\d.]+)\s+' + \
                           r'([\d.]+)\s+([-\d.]+)\s+' + \
                           r'([\d.]+)\s+([-\d.]+)\s+' + \
                           r'([\d.]+)\s+([-\d.]+)\s+' + \
                           r'([\d.]+)\s+([-\d.]+)\s+' + \
                           r'([\d.]+)\s+([-\d.]+)'

        # Pattern for row WITHOUT direction (just period, freq, then RAOs)
        pattern_no_dir = r'\s+([\d.]+)\s+([\d.]+)\s+' + \
                         r'([\d.]+)\s+([-\d.]+)\s+' + \
                         r'([\d.]+)\s+([-\d.]+)\s+' + \
                         r'([\d.]+)\s+([-\d.]+)\s+' + \
                         r'([\d.]+)\s+([-\d.]+)\s+' + \
                         r'([\d.]+)\s+([-\d.]+)\s+' + \
                         r'([\d.]+)\s+([-\d.]+)'

        rao_dict = {}
        current_heading = None

        # Split into lines for sequential processing
        lines = table_text.split('\n')
        logger.info(f"Processing {len(lines)} lines from displacement RAO sections")

        matched_with_dir = 0
        matched_no_dir = 0
        skipped_lines = 0
        unmatched_data_lines = []

        for line in lines:
            # Skip header/separator/page number lines
            stripped = line.strip()
            if not stripped or '---' in line or 'PERIOD' in line or 'SECS' in line:
                skipped_lines += 1
                continue

            # Skip page numbers (lines with just a single digit or small number)
            if stripped.isdigit() and len(stripped) <= 3:
                skipped_lines += 1
                continue

            # Try pattern WITH direction first
            match = re.match(pattern_with_dir, line)
            if match:
                period = float(match.group(1))
                freq = float(match.group(2))
                heading = float(match.group(3))

                # Sanity checks. A rejected direction row is not skipped
                # (D1-01): its continuation rows carry no direction and would
                # otherwise be attributed to the previous heading.
                if not (0.01 < freq < 100 and -180 <= heading <= 180):
                    raise ValueError(
                        "RAO direction row outside the accepted range "
                        f"(0.01 < frequency < 100, -180 <= heading <= 180): "
                        f"frequency={freq}, heading={heading}; "
                        f"line: {line.strip()[:100]!r}"
                    )

                _check_period(period, freq)
                current_heading = heading  # Update current heading

                # Extract RAO data
                x_amp, x_phase = float(match.group(4)), float(match.group(5))
                y_amp, y_phase = float(match.group(6)), float(match.group(7))
                z_amp, z_phase = float(match.group(8)), float(match.group(9))
                rx_amp, rx_phase = float(match.group(10)), float(match.group(11))
                ry_amp, ry_phase = float(match.group(12)), float(match.group(13))
                rz_amp, rz_phase = float(match.group(14)), float(match.group(15))

                # Store in dictionary
                key = (freq, current_heading)
                rao_dict[key] = {
                    'surge': (x_amp, x_phase),
                    'sway': (y_amp, y_phase),
                    'heave': (z_amp, z_phase),
                    'roll': (rx_amp, rx_phase),
                    'pitch': (ry_amp, ry_phase),
                    'yaw': (rz_amp, rz_phase)
                }
                matched_with_dir += 1

            else:
                # Try pattern WITHOUT direction (use current_heading)
                match = re.match(pattern_no_dir, line)
                if match and current_heading is not None:
                    period = float(match.group(1))
                    freq = float(match.group(2))

                    # Sanity check
                    if not (0.01 < freq < 100):
                        continue

                    _check_period(period, freq)
                    # Extract RAO data
                    x_amp, x_phase = float(match.group(3)), float(match.group(4))
                    y_amp, y_phase = float(match.group(5)), float(match.group(6))
                    z_amp, z_phase = float(match.group(7)), float(match.group(8))
                    rx_amp, rx_phase = float(match.group(9)), float(match.group(10))
                    ry_amp, ry_phase = float(match.group(11)), float(match.group(12))
                    rz_amp, rz_phase = float(match.group(13)), float(match.group(14))

                    # Store in dictionary with current heading
                    key = (freq, current_heading)
                    rao_dict[key] = {
                        'surge': (x_amp, x_phase),
                        'sway': (y_amp, y_phase),
                        'heave': (z_amp, z_phase),
                        'roll': (rx_amp, rx_phase),
                        'pitch': (ry_amp, ry_phase),
                        'yaw': (rz_amp, rz_phase)
                    }
                    matched_no_dir += 1
                else:
                    # Check if this looks like a data line that we failed to match
                    if stripped and stripped[0].isdigit():
                        unmatched_data_lines.append(line[:100])

        if not rao_dict:
            raise ValueError("No valid RAO data found")

        logger.info(f"Parsed {matched_with_dir} lines with direction, {matched_no_dir} without direction")
        logger.info(f"Skipped {skipped_lines} header/blank lines from {len(lines)} total lines")

        if unmatched_data_lines:
            logger.warning(f"Found {len(unmatched_data_lines)} data-like lines that didn't match patterns:")
            for i, unmatched in enumerate(unmatched_data_lines[:5]):  # Show first 5
                logger.warning(f"  Unmatched line {i+1}: {unmatched}")

        logger.info(f"Parsed RAO data for {len(rao_dict)} frequency-heading combinations")

        return rao_dict

    #: Half a unit in the last printed place of the listing columns: FREQ is
    #: printed to 0.001 rad/s and DIRECTION to 0.01 degrees (see the shipped
    #: ``docs/domains/aqwa/examples/03_dat/001_ship_raos/001_SHIP_RAOS.LIS``).
    _FREQUENCY_TOLERANCE_RAD_S = 0.0005 + 1e-9
    _HEADING_TOLERANCE_DEG = 0.005 + 1e-9

    def parse_all(
        self,
        *,
        expected_frequency_count: Optional[int] = None,
        expected_frequencies_rad_s: Optional[Sequence[float]] = None,
        expected_headings_deg: Optional[Sequence[float]] = None,
    ) -> Dict:
        """
        Parse all hydrodynamic data from .LIS file.

        Every expected_* argument is a declaration taken independently from
        the input deck, never inferred from this listing. None checks only
        consistency between observed tables.

        Args:
            expected_frequency_count: Positive integer frequency count.
            expected_frequencies_rad_s: Declared frequencies (rad/s). Each
                must match one listed frequency within half a unit of the
                listing's printed 0.001 rad/s place, and the counts must agree.
            expected_headings_deg: Declared wave directions (degrees). The
                set of listed RAO headings must equal this set within half a
                unit of the printed 0.01 degree place.

        Returns:
            Dictionary containing all parsed data

        Raises:
            ValueError: If a declaration is invalid, the observed frequencies
                or headings differ from it, or the observed tables have
                inconsistent grids.
        """
        if expected_frequency_count is not None and (
            isinstance(expected_frequency_count, bool)
            or not isinstance(expected_frequency_count, int)
            or expected_frequency_count <= 0
        ):
            raise ValueError("expected_frequency_count declaration must be a positive integer")
        declared_frequencies = self._declared_values(
            "expected_frequencies_rad_s", expected_frequencies_rad_s, positive=True)
        declared_headings = self._declared_values(
            "expected_headings_deg", expected_headings_deg, positive=False)
        if (declared_frequencies is not None and expected_frequency_count is not None
                and len(declared_frequencies) != expected_frequency_count):
            raise ValueError(
                "expected_frequency_count and expected_frequencies_rad_s declarations "
                f"disagree: {expected_frequency_count} against {len(declared_frequencies)}")

        logger.info(f"Parsing AQWA .LIS file: {self.lis_file.name}")

        try:
            frequencies, periods = self.extract_frequencies_and_periods()
            if (expected_frequency_count is not None
                    and len(frequencies) != expected_frequency_count):
                raise ValueError(
                    "Listing mismatch against declared frequency count: "
                    f"expected {expected_frequency_count}, observed {len(frequencies)}. "
                    "Check the independent deck declaration and listing table rows."
                )
            if declared_frequencies is not None:
                self._require_declared(
                    "frequency (rad/s)", declared_frequencies, frequencies,
                    self._FREQUENCY_TOLERANCE_RAD_S)
            added_mass = self.parse_added_mass_table()
            damping = self.parse_damping_table()
            raos = self.parse_rao_table()

            # Derive headings from actual RAO data keys (more reliable than extract_headings)
            headings = sorted(set(h for f, h in raos.keys()))
            if declared_headings is not None:
                self._require_declared(
                    "RAO heading (deg)", declared_headings, headings,
                    self._HEADING_TOLERANCE_DEG)

            frequency_keys = set(frequencies)
            self._require_grid("added mass table", frequency_keys, set(added_mass))
            self._require_grid("damping table", frequency_keys, set(damping))
            expected_raos = {(frequency, heading)
                             for frequency in frequencies for heading in headings}
            self._require_grid("displacement RAO grid", expected_raos, set(raos))

            result = {
                'frequencies': frequencies,
                'periods': periods,
                'headings': headings,
                'added_mass': added_mass,
                'damping': damping,
                'raos': raos
            }

            logger.success(f"Successfully parsed AQWA .LIS file")
            logger.info(f"  - {len(frequencies)} frequencies")
            logger.info(f"  - {len(headings)} headings: {headings}")
            logger.info(f"  - {len(added_mass)} added mass matrices")
            logger.info(f"  - {len(damping)} damping matrices")
            logger.info(f"  - {len(raos)} RAO data points")

            return result

        except Exception as e:
            logger.error(f"Failed to parse AQWA .LIS file: {str(e)}")
            raise

    @staticmethod
    def _declared_values(name: str, values, *, positive: bool) -> Optional[List[float]]:
        """Validate a declared grid; reject an empty, non-numeric or duplicate one."""
        if values is None:
            return None
        if isinstance(values, (str, bytes)):
            raise ValueError(f"{name} declaration must be a sequence of numbers")
        out: List[float] = []
        for value in values:
            if isinstance(value, bool) or not isinstance(value, (int, float, np.integer, np.floating)):
                raise ValueError(f"{name} declaration must contain only numbers")
            value = float(value)
            if not np.isfinite(value) or (positive and value <= 0):
                raise ValueError(
                    f"{name} declaration values must be finite"
                    + (" and positive" if positive else ""))
            out.append(value)
        if not out:
            raise ValueError(f"{name} declaration must not be empty")
        if len(set(out)) != len(out):
            raise ValueError(f"{name} declaration contains duplicate values")
        return sorted(out)

    @staticmethod
    def _require_declared(label: str, declared: List[float], observed: List[float],
                          tolerance: float) -> None:
        """Match each declared value to one observed value within tolerance."""
        remaining = sorted(observed)
        missing = []
        for value in declared:
            match = next((o for o in remaining if abs(o - value) <= tolerance), None)
            if match is None:
                missing.append(value)
            else:
                remaining.remove(match)
        if missing or remaining:
            raise ValueError(
                f"Listing {label} grid mismatch against the deck declaration: "
                f"declared {len(declared)}, observed {len(observed)}; "
                f"declared but not listed {missing}; listed but not declared {remaining}.")

    @staticmethod
    def _require_grid(table: str, expected: set, actual: set) -> None:
        """Reject partial or surplus membership before a result reaches a caller."""
        missing = sorted(expected - actual)
        surplus = sorted(actual - expected)
        if missing or surplus:
            raise ValueError(
                f"{table} membership mismatch against frequency/observed-heading grid: "
                f"missing {missing}; surplus {surplus}. "
                "Check listing table rows and section boundaries."
            )


# Standalone functions for convenience

def parse_aqwa_lis_file(
    lis_file_path: Path,
    *,
    dat_file: Optional[Path] = None,
    structure: int = 1,
) -> Dict:
    """
    Parse AQWA .LIS file and extract all hydrodynamic data.

    Args:
        lis_file_path: Path to .LIS file
        dat_file: Optional AQWA .DAT input deck of the same run. When given,
            its Deck 6 frequencies and directions for ``structure`` are the
            declarations the listing must match; any mismatch raises.
        structure: Deck 6 ``FDRn`` structure number read from ``dat_file``.

    Returns:
        Dictionary containing frequencies, headings, added_mass, damping, and RAOs
    """
    parser = AQWALISParser(lis_file_path)
    if dat_file is None:
        return parser.parse_all()
    from digitalmodel.hydrodynamics.aqwa.dat_frequency import read_frequency_grid_file

    frequencies, directions = read_frequency_grid_file(dat_file, structure=structure)
    return parser.parse_all(
        expected_frequencies_rad_s=frequencies,
        expected_headings_deg=directions,
    )


def extract_aqwa_frequencies(lis_file_path: Path) -> Tuple[List[float], List[float]]:
    """Extract frequencies and periods from AQWA .LIS file."""
    parser = AQWALISParser(lis_file_path)
    return parser.extract_frequencies_and_periods()


def extract_aqwa_headings(lis_file_path: Path) -> List[float]:
    """Extract wave headings from AQWA .LIS file."""
    parser = AQWALISParser(lis_file_path)
    return parser.extract_headings()


def extract_aqwa_added_mass(lis_file_path: Path) -> Dict[float, np.ndarray]:
    """Extract added mass matrices from AQWA .LIS file."""
    parser = AQWALISParser(lis_file_path)
    return parser.parse_added_mass_table()


def extract_aqwa_damping(lis_file_path: Path) -> Dict[float, np.ndarray]:
    """Extract damping matrices from AQWA .LIS file."""
    parser = AQWALISParser(lis_file_path)
    return parser.parse_damping_table()


def extract_aqwa_raos(lis_file_path: Path) -> Dict[Tuple[float, float], Dict[str, Tuple[float, float]]]:
    """Extract RAO data from AQWA .LIS file."""
    parser = AQWALISParser(lis_file_path)
    return parser.parse_rao_table()
