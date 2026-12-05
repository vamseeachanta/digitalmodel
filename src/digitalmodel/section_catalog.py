# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Production bridge from a W-shape catalogue file to the sections dispatcher.

The catalogue is a YAML mapping ``shapes: {designation: row}`` with dimensions
in inches, as in the repository's ``data/aisc_shapes.yaml``. That file is not
bundled into an installed package, so the caller always passes its path; no
process-global cache is kept. Lengths convert to millimetres by the exact
25.4 mm per inch (NIST SP 811, Appendix B.8). The fillet radius follows the
existing lookup convention r = k_des - tf. The result is the unchanged
millimetre-based ``SectionProperties`` from ``compute_section_properties``:
computed geometric properties, not the catalogue's tabulated reference values,
and no capacity or code-compliance check.
"""

from __future__ import annotations

import math
from numbers import Real
from os import PathLike

import yaml

from digitalmodel import sections

INCH_TO_MM = 25.4
_DIMENSIONS = ("d", "bf", "tf", "tw", "k_des")


def normalize_designation(designation: str) -> str:
    """Normalize a designation to the catalogue key form, e.g. 'w14X90' -> 'W14x90'."""
    return designation.upper().replace("X", "x")


def load_catalog_rows(path: str | PathLike) -> dict:
    """Read ``shapes`` from a catalogue YAML file with the safe loader."""
    with open(path, encoding="utf-8") as stream:
        data = yaml.safe_load(stream)
    if not isinstance(data, dict) or not isinstance(data.get("shapes"), dict):
        raise ValueError("catalogue must be a mapping with a 'shapes' mapping")
    return data["shapes"]


def select_row(rows: dict, designation: str) -> dict:
    """Return a copy of one row; KeyError names the available designations."""
    key = normalize_designation(designation)
    if key not in rows:
        available = ", ".join(sorted(rows))
        raise KeyError(f"Shape '{designation}' not found. Available: {available}")
    if not isinstance(rows[key], dict):
        raise ValueError(f"catalogue row {key} must be a mapping")
    return dict(rows[key])


def _positive(value: object, name: str) -> float:
    if (isinstance(value, bool) or not isinstance(value, Real)
            or not math.isfinite(value) or value <= 0):
        raise ValueError(f"{name} must be a finite positive number")
    return float(value)


def compute_catalog_section(designation: str, *, catalog_path: str | PathLike,
                            mesh_size: float = 10) -> sections.SectionProperties:
    """Compute I-section properties for one catalogue row.

    Args:
        designation: Shape name, normalized as in ``normalize_designation``.
        catalog_path: Catalogue YAML path (required; the data is not bundled).
        mesh_size: Target mesh element area in mm^2; not scaled.

    Raises:
        KeyError: Unknown designation.
        ValueError: Invalid catalogue shape, row dimensions, geometry or mesh
            size; raised before any analysis.
    """
    _positive(mesh_size, "mesh_size")
    key = normalize_designation(designation)
    row = select_row(load_catalog_rows(catalog_path), designation)
    d, bf, tf, tw, k_des = (_positive(row.get(name), name) for name in _DIMENSIONS)
    if not d > 2 * tf:
        raise ValueError("catalogue row requires d > 2*tf")
    if not bf > tw:
        raise ValueError("catalogue row requires bf > tw")
    if not k_des >= tf:
        raise ValueError("catalogue row requires k_des >= tf")
    dimensions = {
        "d": d * INCH_TO_MM, "b": bf * INCH_TO_MM, "t_f": tf * INCH_TO_MM,
        "t_w": tw * INCH_TO_MM, "r": (k_des - tf) * INCH_TO_MM,
        "mesh_size": mesh_size, "label": key,
    }
    return sections.compute_section_properties("i_section", dimensions)
