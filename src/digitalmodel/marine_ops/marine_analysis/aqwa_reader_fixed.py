"""ANSYS AQWA .lis file parser using Fortran fixed-width format.

This module provides functionality to parse ANSYS AQWA output files using
fixed character positions and requiring six complete response pairs per row.
"""

import re
from pathlib import Path
from typing import Any, Dict, Iterator

import numpy as np

from digitalmodel.common.validate import finite, finite_values, non_negative_values, positive


class AQWAFileError(Exception):
    """Exception raised for AQWA file parsing errors."""
    pass


class AQWAReaderFixed:
    """Parser for ANSYS AQWA .lis output files using fixed-width format."""

    def __init__(self):
        """Initialize AQWA reader with parsing patterns."""
        # Pattern to find displacement RAO sections (not VEL or ACC)
        self.rao_section_pattern = re.compile(
            r'R\.A\.O\.S-VARIATION\s+WITH\s+WAVE\s+DIRECTION\b'
        )

        # Pattern to match the data header
        self.header_pattern = re.compile(
            r'PERIOD\s+FREQ\s+DIRECTION\s+X\s+Y\s+Z\s+RX\s+RY\s+RZ'
        )

        # Each value is approximately 9 characters wide
        self.value_width = 9

    def parse_lis_file(self, file_path: str | Path) -> Dict[str, Any]:
        """Read one complete displacement result from a text listing path.

        Repeated pages must have the same structure and reference title.
        Every frequency must have the same headings across the joined grid.
        """
        try:
            # Keep invalid characters in their columns so a bad field fails.
            with Path(file_path).open(encoding="utf-8", errors="replace") as f:
                content = f.read()
        except Exception as e:
            raise AQWAFileError(f"Failed to read file {file_path}: {str(e)}")

        rao_data = self._parse_rao_section_fixed(content)

        frequencies = sorted(rao_data)
        all_headings = set()
        for freq_data in rao_data.values():
            all_headings.update(freq_data.keys())
        headings = sorted(all_headings)
        # Check completeness only after combining all displacement pages.
        for freq in frequencies:
            if set(rao_data[freq]) != all_headings:
                raise AQWAFileError(
                    f"Incomplete RAO grid: frequency {freq} lacks headings "
                    f"{sorted(all_headings - set(rao_data[freq]))}")

        raos = {
            dof: {
                field: np.array([[rao_data[f][h][dof][field] for h in headings] for f in frequencies])
                for field in ("amplitude", "phase")
            }
            for dof in ("surge", "sway", "heave", "roll", "pitch", "yaw")
        }

        return {
            'frequencies': np.array(frequencies),
            'headings': np.array(headings),
            'raos': raos
        }

    def _displacement_rows(self, content: str) -> Iterator[str]:
        """Yield fixed-width rows from consecutive pages of one listing result."""
        # Split before each title, so velocity and acceleration never enter
        # the grid. A repeated hydrodynamic title includes the structure
        # number and the point about which the responses are reported.
        blocks = re.split(
            r"(?m)(?=^[ \t]*(?:(?:\* +)*H Y D R O D Y N A M I C|"
            r"(?:(?:VEL|ACC)\s+)?R\.A\.O\.S-VARIATION|WAVE DRIFT|END OF|\*{10,} *$))",
            content,
        )
        title = ""
        result = None
        ended = False
        for block in blocks:
            block = block.lstrip()
            if block.lstrip("* ").startswith("H Y D R O D Y N A M I C"):
                title = " ".join(block.split())
                continue
            if not self.rao_section_pattern.match(block):
                ended = result is not None
                continue
            if ended or (result is not None and title != result):
                raise AQWAFileError("Multiple RAO structures or results in listing")
            result = title
            header = self.header_pattern.search(block)
            if not header:
                raise AQWAFileError("Could not find data header in RAO section")
            rows = block[header.end():].split("\n")[4:]
            data = [line for line in rows if line.strip(" -\t") and line.strip() != "1"]
            if not data:
                raise AQWAFileError("Displacement RAO page contains no data")
            yield from data
        if result is None:
            raise AQWAFileError("No displacement RAO sections found in the AQWA file")

    def _parse_rao_section_fixed(self, section: str) -> Dict[float, Dict[float, Dict[str, Dict[str, float]]]]:
        """Read a fixed-width text table with positive periods and frequencies.

        Only two blank axis fields continue a frequency. Each row needs a
        finite heading and six nonnegative amplitudes with finite phases.
        """
        rao_data = {}
        current_freq = None
        for line in self._displacement_rows(section):
            # Adjacent Fortran fields need no whitespace between them.
            period, frequency = line[:8], line[8:16]
            try:
                if "_" in line:  # float() accepts Python digit separators
                    raise ValueError("invalid numeric field")
                if period.strip() or frequency.strip():
                    positive("period", float(period))
                    current_freq = positive("frequency", float(frequency))
                direction = finite("direction", float(line[16:27]))
                values = [float(line[pos:pos + self.value_width])
                          for pos in range(27, 27 + 12 * self.value_width, self.value_width)]
                amplitudes = non_negative_values("amplitudes", values[::2])
                phases = finite_values("phases", values[1::2])
            except ValueError as exc:
                raise AQWAFileError("Incomplete or invalid fixed-width RAO row") from exc
            if current_freq is None:
                raise AQWAFileError("RAO continuation needs a frequency")
            raos = rao_data.setdefault(current_freq, {})
            response = {
                dof: {"amplitude": amplitudes[i], "phase": phases[i]}
                for i, dof in enumerate(("surge", "sway", "heave", "roll", "pitch", "yaw"))
            }
            if direction in raos and raos[direction] != response:
                raise AQWAFileError("Conflicting RAO rows at one frequency and heading")
            raos[direction] = response
        return rao_data
