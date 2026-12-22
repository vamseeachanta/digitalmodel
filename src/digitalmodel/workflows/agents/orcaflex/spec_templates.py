"""Look up complete OrcaFlex specs in the checkout's public template catalogue."""

from pathlib import Path

import yaml

_LIBRARY = Path(__file__).resolve().parents[5] / "docs/domains/orcaflex/library/templates"
# Starting examples for broad queries. Specific catalogue names take precedence.
_EXAMPLES = {
    "installation": "installation_subsea",
    "jumper": "jumper_rigid_subsea",
    "mooring": "mooring_buoy",
    "pipeline": "pipeline_installation",
    "riser": "riser_catenary",
    "vessel": "wind_turbine_fixed",
}


def get_orcaflex_template(structure_type: str) -> Path:
    """Return the complete spec.yml path for a catalogue name or structure family.

    Requires the repository docs tree. No solver is imported or invoked.
    """
    catalogue = yaml.safe_load((_LIBRARY / "catalog.yaml").read_text(encoding="utf-8"))
    entries = {entry["name"]: entry["path"] for entry in catalogue["templates"]}
    key = structure_type.strip().lower().replace("-", "_")
    name = key if key in entries else _EXAMPLES.get(key)
    if name not in entries:
        choices = ", ".join(sorted(entries.keys() | _EXAMPLES.keys()))
        raise ValueError(f"Unknown OrcaFlex template {structure_type!r}. Choose from {choices}")
    path = (_LIBRARY / entries[name]).resolve(strict=True)
    if path != _LIBRARY / name / "spec.yml" or not path.is_file():
        raise ValueError(f"Unexpected catalogue path for {name}")
    return path
