"""Pydantic schema for per-module manifest.yaml validation.

Each digitalmodel calculation module has a manifest.yaml that maps its
functions to standard clauses and equations (D-05/D-06 traceability).

Exports:
    ModuleManifest  -- top-level model for a module's manifest.yaml
    FunctionEntry   -- one function's traceability mapping
    StandardRef     -- reference to the governing standard
    validate_manifest_file -- load + validate a YAML file, returning ModuleManifest
"""

from pathlib import Path
from typing import Annotated

import yaml
from pydantic import BaseModel, Field, StringConstraints

Identifier = Annotated[str, StringConstraints(strip_whitespace=True, min_length=1)]


class _ManifestLoader(yaml.SafeLoader):
    """Reject repeated keys before construction can overwrite source metadata.

    Every mapping's own keys are checked once over the composed tree, before
    SafeLoader flattens merges. Flattening copies an inline merge source's
    pairs without constructing that mapping, and rewrites shared anchored
    mappings in place, so a later check would miss ``<<: {id: A, id: B}``
    or misread a legitimate override. An explicit key that overrides an
    inherited one remains allowed (YAML merge key type, yaml.org/type/merge).
    A repeated merge key ``<<`` is refused like any repeated key; a sequence
    ``<<: [*a, *b]`` remains the way to merge several sources.
    """

    def construct_document(self, node):
        self._check_unique_keys(node)
        return super().construct_document(node)

    def _check_unique_keys(self, root):
        stack, visited = [root], set()
        while stack:
            node = stack.pop()
            if id(node) in visited:
                continue
            visited.add(id(node))
            if isinstance(node, yaml.SequenceNode):
                stack.extend(node.value)
            elif isinstance(node, yaml.MappingNode):
                seen, merged = set(), False
                for key_node, value_node in node.value:
                    stack.append(value_node)
                    if key_node.tag == "tag:yaml.org,2002:merge":
                        # Its source mappings are checked as nodes. A second
                        # merge key would replace the first; YAML 1.1 keys are
                        # unique and several sources go in one sequence.
                        if merged:
                            raise yaml.YAMLError("duplicate manifest key '<<'; "
                                                 "list merge sources in one sequence")
                        merged = True
                        continue
                    key = (self.construct_object(key_node)
                           if isinstance(key_node, yaml.ScalarNode) else None)
                    if not isinstance(key, str):
                        raise yaml.YAMLError("manifest keys must be strings")
                    if key in seen:
                        raise yaml.YAMLError(f"duplicate manifest key {key!r}")
                    seen.add(key)


class StandardRef(BaseModel):
    """Reference to the primary engineering standard governing a module."""

    id: Identifier  # e.g. "DNV-RP-F109"
    edition: Annotated[int, Field(strict=True, gt=0)] | Identifier  # e.g. 2021 or "2021-09"
    title: Identifier  # Full title of the standard


class FunctionEntry(BaseModel):
    """One function's traceability mapping to a standard clause/equation."""

    name: Identifier  # Python function name
    clause: Identifier  # e.g. "S3.2.1"
    equation: str = ""  # e.g. "Eq 3.1" (optional for lookup/table functions)
    description: str  # Human-readable description
    standard: Identifier | None = None
    assumed_factors: str | None = None
    submodule: Identifier | None = None
    inputs: list[str] = []  # Parameter names
    outputs: list[str] = []  # Return value descriptions


class ModuleManifest(BaseModel):
    """Top-level schema for a module's manifest.yaml file.

    Requires at least one function entry to ensure every manifest
    provides meaningful traceability data.
    """

    module: Identifier  # Module path e.g. "subsea/on_bottom_stability"
    description: str  # Module description
    primary_standard: StandardRef
    functions: list[FunctionEntry] = Field(..., min_length=1)


def validate_manifest_file(path: Path | str) -> ModuleManifest:
    """Load and validate a manifest.yaml file.

    Args:
        path: Path to the manifest.yaml file.

    Returns:
        ModuleManifest instance if valid.

    Raises:
        ValueError: If the manifest is invalid, with the file path in the message.
        FileNotFoundError: If the file does not exist.
    """
    path = Path(path)
    try:
        with path.open(encoding="utf-8") as f:
            data = yaml.load(f, Loader=_ManifestLoader)
        return ModuleManifest.model_validate(data)
    except (yaml.YAMLError, ValueError) as e:
        raise ValueError(f"Invalid manifest at {path}: {e}") from e
