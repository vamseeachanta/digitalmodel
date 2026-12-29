"""Auto-detect OrcaFlex file format (spec, modular, single)."""

from __future__ import annotations

from enum import Enum
from pathlib import Path

from .modular_to_single import ModularToSingleConverter
from ..yaml_utils import load_yaml_document
from ..yaml_validator import VALID_TOP_LEVEL_SECTIONS


class FormatType(str, Enum):
    """OrcaFlex file format types."""

    SPEC = "spec"
    MODULAR = "modular"
    SINGLE = "single"


def detect_format(path: Path) -> FormatType:
    """Detect the OrcaFlex format of a file or directory.

    Detection rules:
    - Directory with master.yml + includes/ -> modular
    - File with 'metadata' + 'pipeline' top-level keys -> spec
    - File with OrcaFlex section keys (General, Environment, etc.) -> single
    - List with 'includefile' entries -> modular (master.yml itself)

    Args:
        path: Path to file or directory.

    Returns:
        Detected FormatType.

    Raises:
        ValueError: If format cannot be determined.
    """
    path = Path(path)

    # Directory detection
    if path.is_dir():
        master = path / 'master.yml'
        includes = path / 'includes'
        if master.exists() and includes.is_dir():
            return FormatType.MODULAR
        raise ValueError(
            f"Directory '{path}' does not contain master.yml + includes/"
        )

    # File detection
    if not path.is_file():
        raise ValueError(f"Path '{path}' does not exist")

    data = load_yaml_document(path)

    if data is None:
        raise ValueError(f"File '{path}' is empty or invalid YAML")

    # Spec: has 'metadata' + 'pipeline' (or 'metadata' + 'environment').
    # Checked before includes: a spec's generic objects may name native
    # IncludeFile entries, which do not make the spec a modular model.
    if isinstance(data, dict):
        top_keys = set(data.keys())
        if 'metadata' in top_keys and ('pipeline' in top_keys or 'environment' in top_keys):
            return FormatType.SPEC

    if ModularToSingleConverter._extract_includefiles(data):
        return FormatType.MODULAR

    if isinstance(data, list):
        raise ValueError(f"File '{path}' is a YAML list but not a modular master")

    if not isinstance(data, dict):
        raise ValueError(f"File '{path}' has unexpected YAML structure: {type(data)}")

    # Single: has OrcaFlex section keys
    if top_keys & VALID_TOP_LEVEL_SECTIONS:
        return FormatType.SINGLE

    raise ValueError(
        f"Cannot determine format of '{path}'. "
        f"Top-level keys: {sorted(top_keys)}"
    )
