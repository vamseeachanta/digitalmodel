"""ANSYS AQWA .lis file parser using Fortran fixed-width format.

This module provides functionality to parse ANSYS AQWA output files using
fixed character positions and requiring six complete response pairs per row.
"""

import re
from typing import Dict, List, Tuple, Any, Optional
import numpy as np
from pathlib import Path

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
            r'(?<!VEL\s)(?<!ACC\s)R\.A\.O\.S-VARIATION\s+WITH\s+WAVE\s+DIRECTION'
        )
        
        # Pattern to match the data header
        self.header_pattern = re.compile(
            r'PERIOD\s+FREQ\s+DIRECTION\s+X\s+Y\s+Z\s+RX\s+RY\s+RZ'
        )
        
        # Fixed column positions based on Fortran format
        # For full lines (with period, freq, direction)
        self.full_line_format = {
            'period': (0, 8),      # Columns 1-8
            'freq': (8, 16),       # Columns 9-16
            'direction': (16, 27), # Columns 17-27
            'data_start': 27       # Data starts at column 28
        }
        
        # For continuation lines (direction only)
        self.cont_line_format = {
            'direction': (19, 27), # Columns 20-27
            'data_start': 27       # Data starts at column 28
        }
        
        # Each value is approximately 9 characters wide
        self.value_width = 9
    
    def parse_lis_file(self, file_path: str) -> Dict[str, Any]:
        """Read a listing path with a complete fixed-width displacement grid."""
        try:
            # Keep invalid characters in their columns so a bad field fails.
            with Path(file_path).open(encoding="utf-8", errors="replace") as f:
                content = f.read()
        except Exception as e:
            raise AQWAFileError(f"Failed to read file {file_path}: {str(e)}")
        
        # Find all displacement RAO sections
        sections = self._find_displacement_rao_sections(content)
        if not sections:
            raise AQWAFileError("No displacement RAO sections found in the AQWA file")
        
        # Use the last section
        last_section = sections[-1]
        
        # Parse the RAO data using fixed-width format
        rao_data = self._parse_rao_section_fixed(last_section)
        
        # Convert to required format
        frequencies = sorted(list(rao_data.keys()))
        all_headings = set()
        for freq_data in rao_data.values():
            all_headings.update(freq_data.keys())
        headings = sorted(list(all_headings))
        # A heading missing at one frequency would otherwise be filled with a
        # zero response below. AQWA prints every heading at every frequency.
        for freq in frequencies:
            if set(rao_data[freq]) != all_headings:
                raise AQWAFileError(
                    f"Incomplete RAO grid: frequency {freq} lacks headings "
                    f"{sorted(all_headings - set(rao_data[freq]))}")
        
        # Create arrays
        n_freq = len(frequencies)
        n_head = len(headings)
        
        raos = {
            dof: {
                'amplitude': np.zeros((n_freq, n_head)),
                'phase': np.zeros((n_freq, n_head))
            }
            for dof in ['surge', 'sway', 'heave', 'roll', 'pitch', 'yaw']
        }
        
        # Fill arrays
        for i, freq in enumerate(frequencies):
            for j, heading in enumerate(headings):
                if heading in rao_data[freq]:
                    for dof in raos:
                        if dof in rao_data[freq][heading]:
                            raos[dof]['amplitude'][i, j] = rao_data[freq][heading][dof]['amplitude']
                            raos[dof]['phase'][i, j] = rao_data[freq][heading][dof]['phase']
        
        return {
            'frequencies': np.array(frequencies),
            'headings': np.array(headings),
            'raos': raos
        }
    
    def _find_displacement_rao_sections(self, content: str) -> List[str]:
        """Split listing text at response tables and printed section titles."""
        sections = []
        
        for match in self.rao_section_pattern.finditer(content):
            tail = content[match.end():]
            boundary = re.search(
                r"(?m)^.*R\.A\.O\.S-VARIATION|^ *(?:\*{10,} *$|"
                r"(?:\* +)*H Y D R O D Y N A M I C|WAVE DRIFT|END OF)",
                tail,
            )
            end = match.end() + boundary.start() if boundary else len(content)
            sections.append(content[match.start():end])

        return sections
    
    def _parse_rao_section_fixed(self, section: str) -> Dict[float, Dict[float, Dict[str, Dict[str, float]]]]:
        """Read a fixed-width text table with positive periods and frequencies.

        Only two blank axis fields continue a frequency. Each row needs a
        finite heading and six nonnegative amplitudes with finite phases.
        """
        lines = section.split('\n')
        
        # Find the header line
        header_idx = -1
        for i, line in enumerate(lines):
            if self.header_pattern.search(line):
                header_idx = i
                break
        
        if header_idx == -1:
            raise AQWAFileError("Could not find data header in RAO section")
        
        # Skip to the actual data (skip header, separator, units, separator)
        data_start = header_idx + 4
        
        rao_data = {}
        current_freq = None
        for line in lines[data_start:]:
            if not line.strip(" -\t") or line.strip() == "1":  # rules and page breaks
                continue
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
