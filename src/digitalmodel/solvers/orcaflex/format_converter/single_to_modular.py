"""Convert single monolithic OrcaFlex YAML to modular format.

Promoted from scripts/conversion/yaml_to_include.py.
Uses canonical OrcaFlexDumper from yaml_utils.
"""

from __future__ import annotations

from datetime import datetime
from pathlib import Path
from typing import Any

import yaml

from ..yaml_utils import OrcaFlexDumper, orcaflex_dump, orcaflex_load
from .protocols import ConversionReport
from .section_mapping import INPUT_PARAMETERS, SECTION_MAPPING

# Sections with no entry in SECTION_MAPPING are quarantined in a file that sorts AFTER all
# known include files, so they can never break declaration order by being
# included before the objects they reference.
_UNMAPPED_FILENAME = '99_unmapped.yml'


def _first_wave_train(wave_trains: object) -> object:
    """Return the first wave train, or None when there is none.

    OrcaFlex text models write ``WaveTrains`` either as a list of trains
    (each with a ``Name``) or as a mapping keyed by train name (#9068).
    The first train is taken in file order for both.  ``None`` or an
    empty list/mapping gives ``None``; any other type raises
    ``ValueError`` naming the field.
    """
    if wave_trains is None:
        return None
    if isinstance(wave_trains, list):
        return wave_trains[0] if wave_trains else None
    if isinstance(wave_trains, dict):
        return next(iter(wave_trains.values()), None)
    raise ValueError(
        "Environment.WaveTrains must be a list or a mapping of wave trains, "
        f"not {type(wave_trains).__name__}"
    )


class SingleToModularConverter:
    """Convert a single monolithic OrcaFlex YAML to modular format.

    Output structure:
        output_dir/
            master.yml              # Include directives + header
            includes/               # Section-per-file
                01_general.yml
                03_environment.yml
                ...
            inputs/
                parameters.yml      # Extracted input parameters
    """

    def __init__(self, source_path: Path, output_dir: Path | None = None):
        self.source_path = Path(source_path)
        self.output_dir = (
            Path(output_dir)
            if output_dir
            else self.source_path.parent / self.source_path.stem
        )

    def convert(
        self, source: Path | None = None, target: Path | None = None
    ) -> ConversionReport:
        """Convert a single nonempty YAML mapping to a modular directory.

        Args:
            source: Optional input file path overriding the configured source.
            target: Optional directory path overriding the configured output.

        Returns:
            A failed report on a read error, before creating output.
        """
        src = Path(source) if source is not None else self.source_path
        tgt = Path(target) if target is not None else self.output_dir

        try:
            data, header_lines = orcaflex_load(src)
            if not isinstance(data, dict) or not data:
                raise ValueError("Source file is empty or invalid")
        except (OSError, ValueError, yaml.YAMLError) as exc:
            return ConversionReport(
                success=False,
                source_format="single",
                target_format="modular",
                source_path=src,
                target_path=tgt,
                warnings=[f"Cannot read source {src}: {exc}"],
            )

        # Extract input parameters
        input_params = self._extract_input_parameters(data)

        # Group data by target filename
        file_groups = self._group_by_filename(data)

        warnings: list[str] = []
        unknown_sections = [
            key for key in data
            if key not in SECTION_MAPPING
        ]
        if unknown_sections:
            warnings.append(
                f"Unknown sections placed in {_UNMAPPED_FILENAME} "
                f"(included last): {', '.join(unknown_sections)}"
            )

        includes_dir = tgt / "includes"
        includes_dir.mkdir(parents=True, exist_ok=True)
        inputs_dir = tgt / "inputs"
        inputs_dir.mkdir(exist_ok=True)

        # Generate include files
        include_files: list[str] = []
        for filename, section_data in file_groups.items():
            self._write_include_file(
                includes_dir / filename,
                section_data,
                src.name,
            )
            include_files.append(filename)

        include_files.sort()

        # Generate master.yml
        self._write_master_file(
            tgt / "master.yml",
            header_lines,
            include_files,
            input_params,
        )

        # Generate parameters.yml
        if input_params:
            self._write_parameters_file(
                inputs_dir / "parameters.yml",
                input_params,
                src.name,
            )

        return ConversionReport(
            success=True,
            source_format="single",
            target_format="modular",
            source_path=src,
            target_path=tgt,
            warnings=warnings,
        )

    def supported_formats(self) -> tuple[str, str]:
        return ("single", "modular")

    def _extract_input_parameters(self, data: dict) -> dict[str, Any]:
        """Extract key parameters for parametric analysis."""
        inputs: dict[str, Any] = {}

        for section, params in INPUT_PARAMETERS.items():
            if section in data:
                section_data = data[section]
                if not isinstance(section_data, dict):
                    continue
                for yaml_key, input_key in params.items():
                    if yaml_key in section_data:
                        value = section_data[yaml_key]
                        if value is not None and value != "~":
                            inputs[input_key] = value

        # Extract wave parameters from the first wave train (#9068: a
        # list or a mapping keyed by train name).
        if "Environment" in data:
            env = data["Environment"]
            if isinstance(env, dict):
                wave = _first_wave_train(env.get("WaveTrains"))
                if isinstance(wave, dict):
                    # Deterministic trains carry WaveHeight/WavePeriod and
                    # spectral trains WaveHs with WaveTp or WaveTz (#4962:
                    # the spectral keys were dropped).  The existing key
                    # names hs/tp are kept; wave_type says which kind of
                    # height and period they are.
                    for yaml_key, input_key in (
                        ("WaveType", "wave_type"),
                        ("WaveHeight", "hs"),
                        ("WaveHs", "hs"),
                        ("WavePeriod", "tp"),
                        ("WaveTp", "tp"),
                        ("WaveTz", "tz"),
                        ("WaveDirection", "wave_direction"),
                        ("WaveGamma", "gamma"),
                    ):
                        if wave.get(yaml_key) is not None:
                            inputs[input_key] = wave[yaml_key]

        return inputs

    def _group_by_filename(self, data: dict) -> dict[str, dict]:
        """Group flat OrcaFlex data by target include filename.

        Multiple OrcaFlex sections can map to the same file
        (e.g., 6DBuoys, Buoys, 3DBuoys all map to 08_buoys.yml).
        This method accumulates them correctly.
        """
        file_groups: dict[str, dict] = {}

        for key, value in data.items():
            if key in SECTION_MAPPING:
                filename = SECTION_MAPPING[key]
            else:
                # Unknown sections are quarantined LAST in the include
                # order (never in 01_general.yml, which would be included
                # before the objects they may reference).
                filename = _UNMAPPED_FILENAME

            if filename not in file_groups:
                file_groups[filename] = {}
            file_groups[filename][key] = value

        return file_groups

    def _write_include_file(
        self, path: Path, section_data: dict, source_name: str
    ) -> None:
        """Write a single include file."""
        # Use first key as section label for the comment header
        first_key = next(iter(section_data), "Unknown")
        header = (
            f"# {first_key} Configuration\n"
            f"# Generated from: {source_name}\n"
            f"# Date: {datetime.now().strftime('%Y-%m-%d %H:%M:%S')}"
        )
        orcaflex_dump(section_data, path, header=header)

    def _write_master_file(
        self,
        path: Path,
        header_lines: list[str],
        include_files: list[str],
        input_params: dict,
    ) -> None:
        """Write the master.yml file."""
        header = (
            "\n".join(header_lines)
            if header_lines
            else "%YAML 1.1\n# Type: Model\n---"
        )

        lines = [header]

        # Input parameters as comments
        if input_params:
            lines.append("# Input Parameters (for parametric analysis)")
            lines.append("# See inputs/parameters.yml for extracted values:")
            for key, value in input_params.items():
                lines.append(f"#   {key}: {value}")
            lines.append("#")

        # Include directives
        lines.append("# Include files")
        for inc_file in include_files:
            lines.append(f"- includefile: includes/{inc_file}")
        lines.append("")

        path.write_text("\n".join(lines))

    def _write_parameters_file(
        self, path: Path, input_params: dict, source_name: str
    ) -> None:
        """Write the parameters.yml file."""
        header = (
            f"# Input Parameters for Parametric Analysis\n"
            f"# Source: {source_name}\n"
            f"# Generated: {datetime.now().strftime('%Y-%m-%d %H:%M:%S')}\n"
        )
        content = yaml.dump(
            input_params,
            Dumper=OrcaFlexDumper,
            default_flow_style=False,
            sort_keys=False,
        )
        path.write_text(f"{header}\n{content}")
