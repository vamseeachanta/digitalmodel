"""Convert modular OrcaFlex format to single monolithic YAML.

Extracted and enhanced from the merge logic in:
- modular_input_validation/level_3_physical.py (lines 130-201)
- modular_input_validation/utils.py (extract_includefiles, resolve_include_path)
"""

from __future__ import annotations

from pathlib import Path
from typing import Any

import yaml

from ..model_merge import merge_include, merge_native
from ..yaml_utils import orcaflex_dump, orcaflex_load
from .protocols import ConversionReport


class ModularToSingleConverter:
    """Convert modular OrcaFlex format (master.yml + includes/) to single file.

    Loads master.yml, resolves all includefile directives, deep-merges
    include contents, and writes a single flat YAML file.
    """

    def __init__(self, master_path: Path | None = None):
        self.master_path = Path(master_path) if master_path else None

    def convert(
        self, source: Path | None = None, target: Path | None = None
    ) -> ConversionReport:
        """Execute the conversion.

        Args:
            source: Path to master.yml or modular directory.
            target: Path for output single YAML file.

        Returns:
            ConversionReport with conversion results.
        """
        src = Path(source) if source else self.master_path
        if src is None:
            raise ValueError("No source path provided")

        # Resolve master.yml path
        if src.is_dir():
            master = src / "master.yml"
        else:
            master = src

        try:
            master_data, header_lines = orcaflex_load(master)
        except (OSError, ValueError, yaml.YAMLError) as exc:
            warning = (f"Master file not found: {master}" if isinstance(exc, FileNotFoundError)
                       else f"Cannot read master {master}: {exc}")
            return ConversionReport(
                success=False,
                source_format="modular",
                target_format="single",
                source_path=master,
                target_path=Path(target) if target else Path(),
                warnings=[warning],
            )

        tgt = (
            Path(target) if target else master.parent / f"{master.parent.name}.yml"
        )

        warnings: list[str] = []

        # Extract includefile paths
        include_paths = self._extract_includefiles(master_data)

        if not include_paths:
            warnings.append("No includefile directives found in master.yml")

        # Merge master content and all includes
        include_warnings: list[str] = []
        merged = self._merge_master(master, master_data, include_warnings)
        warnings += include_warnings
        if include_warnings:
            # A model without all its includes is not the model (#4962)
            return ConversionReport(
                success=False,
                source_format="modular",
                target_format="single",
                source_path=master,
                target_path=tgt,
                warnings=warnings,
            )

        # Write output with preserved header
        header = "\n".join(header_lines) if header_lines else None
        orcaflex_dump(merged, tgt, header=header)

        return ConversionReport(
            success=True,
            source_format="modular",
            target_format="single",
            source_path=master,
            target_path=tgt,
            warnings=warnings,
        )

    def supported_formats(self) -> tuple[str, str]:
        return ("modular", "single")

    def merge_to_dict(self, master_path: Path) -> dict[str, Any]:
        """Merge all includes into a single dict (useful for chaining).

        Args:
            master_path: Path to master.yml.

        Returns:
            Merged dictionary of all include contents.
        """
        master_data, _ = orcaflex_load(master_path)
        warnings = []
        merged = self._merge_master(master_path, master_data, warnings)
        if warnings:
            raise ValueError("; ".join(warnings))
        return merged

    def _merge_master(
        self, master: Path, master_data: Any, warnings: list[str]
    ) -> dict[str, Any]:
        """Merge master content and all includefile contents into one dict.

        Handles both master formats:
        - list format: separate fragments can add top-level named objects.
        - dict format: the master's own sections are preserved.  An
          ``includefile`` directive inside a section pulls the include's
          content into THAT section (OrcaFlex interprets section-scoped
          includes in the section's context), while a top-level
          ``includefile`` key merges at the top level. Within each mapping
          native sequence assignments replace the earlier sequence in full.
          Overlapping assignments with New or Selected* fail before writing.
        """
        active = {master.resolve()}

        def resolve(node, source, section=None):
            """Expand a loaded YAML node relative to its file and optional section name."""
            if isinstance(node, list):
                return [resolve(item, source) for item in node]
            if not isinstance(node, dict):
                return node
            # The loader allows at most one include. Keep the assignments on
            # each side together so a merge sees the entire selection context.
            result = {}
            local = {}
            for key, value in node.items():
                if key not in ("includefile", "IncludeFile"):
                    local[key] = resolve(value, source, key)
                    continue
                if not isinstance(value, str) or not value.strip():
                    warnings.append(f"Invalid include in {source.name}")
                    continue
                path = self._resolve_include_path(source, value).resolve()
                if path in active:
                    warnings.append(f"Cyclic include: {value}")
                    continue
                if not path.is_file():
                    warnings.append(f"Include file not found: {value}")
                    continue
                try:
                    data, _ = orcaflex_load(path)
                except (OSError, ValueError, yaml.YAMLError) as exc:
                    warnings.append(f"Cannot read include {value}: {exc}")
                    continue
                if not data or not isinstance(data, dict):
                    warnings.append(f"Include file has no sections: {value}")
                    continue
                if set(data) == {section} and isinstance(data[section], dict):
                    data = data[section]
                active.add(path)
                result = merge_native(local, resolve(data, path, section))
                local = {}
                active.remove(path)
            return merge_native(result, local)

        merged = {}
        for entry in master_data if isinstance(master_data, list) else [master_data]:
            if not isinstance(entry, dict) or not entry:
                warnings.append("Expected a nonempty mapping in the master")
                continue
            try:
                merged = merge_include(merged, resolve(entry, master))
            except ValueError as exc:
                warnings.append(str(exc))
                return {}
        if not merged:
            warnings.append("Master contains no model sections")
        return merged

    @staticmethod
    def _extract_includefiles(data: Any) -> list[str]:
        """Recursively extract all includefile references.

        Handles both list format (master.yml) and nested dict format.
        """
        includefiles: list[str] = []

        def traverse(obj: Any) -> None:
            if isinstance(obj, dict):
                for key, value in obj.items():
                    if key in ("includefile", "IncludeFile"):
                        includefiles.append(str(value))
                    else:
                        traverse(value)
            elif isinstance(obj, list):
                for item in obj:
                    traverse(item)

        if data:
            traverse(data)
        return includefiles

    @staticmethod
    def _resolve_include_path(master_file: Path, include_file: str) -> Path:
        """Resolve include path relative to master file directory."""
        inc = Path(include_file)
        if inc.is_absolute():
            return inc
        return (master_file.parent / inc).resolve()
