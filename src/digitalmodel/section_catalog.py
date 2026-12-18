# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Section properties from a catalogue designation, through an explicit catalogue path.

``compute_catalog_section("W14x90", catalog_path="data/aisc_shapes.yaml")`` reads
one row of inch dimensions, converts it to millimetres and calls the existing
``i_section`` dispatcher. The result is computed from the geometry; it is not the
catalogue's tabulated property value. The catalogue is not part of the installed
package, so the caller always names the file. The file is read on every call: no
process-wide cache can return a stale row.

Catalogue format: a mapping ``shapes: {designation: {d, bf, tf, tw, k_des, ...}}``
with lengths in inches. The root fillet radius is ``k_des - tf``, the convention
``scripts/integrations/aisc_section_lookup.py`` already uses.
"""

from __future__ import annotations

from collections.abc import Mapping
from math import isfinite
from numbers import Real
from pathlib import Path

import yaml

from digitalmodel.sections import SectionProperties, compute_section_properties

IN_TO_MM = 25.4  # Exact: NIST SP 811, appendix B.8.
_DIMENSIONS = ("d", "bf", "tf", "tw", "k_des")


def normalize_designation(designation: str) -> str:
    """Return the catalogue spelling, e.g. ``w14X90`` becomes ``W14x90``."""
    return designation.upper().replace("X", "x")


def load_shapes(catalog_path: str | Path) -> dict:
    """Read the ``shapes`` mapping of a catalogue file without caching it.

    Raises:
        OSError: The file cannot be read.
        yaml.YAMLError: The file is not valid YAML.
        ValueError: The file has no ``shapes`` mapping.
    """
    with open(catalog_path, encoding="utf-8") as stream:
        data = yaml.safe_load(stream)
    shapes = data.get("shapes") if isinstance(data, Mapping) else None
    if not isinstance(shapes, Mapping):
        raise ValueError("catalogue must contain a 'shapes' mapping")
    return dict(shapes)


def select_row(shapes: Mapping, designation: str) -> dict:
    """Return a copy of one catalogue row, or raise KeyError naming the choices."""
    key = normalize_designation(designation)
    if key not in shapes:
        available = ", ".join(sorted(shapes))
        raise KeyError(f"Shape '{designation}' not found. Available: {available}")
    if not isinstance(shapes[key], Mapping):
        raise ValueError(f"catalogue row '{key}' must be a mapping")
    return dict(shapes[key])


def _positive(value: object, name: str) -> float:
    if isinstance(value, bool) or not isinstance(value, Real):
        raise ValueError(f"{name} must be a plain number")
    if not isfinite(value) or value <= 0:
        raise ValueError(f"{name} must be finite and positive")
    return float(value)


def compute_catalog_section(
    designation: str, *, catalog_path: str | Path, mesh_size: float = 10
) -> SectionProperties:
    """Compute properties of a catalogue I-section in millimetre units.

    Args:
        designation: Catalogue name; letter case is ignored.
        catalog_path: YAML catalogue with dimensions in inches.
        mesh_size: Target mesh element area [mm^2]; not a length in inches.

    Returns:
        The ``SectionProperties`` of ``compute_i_section``, labelled with the
        catalogue designation. No strength or code check is made.

    Raises:
        KeyError: The designation is not in the catalogue.
        ValueError: The catalogue, a dimension or the mesh area is invalid.
        OSError, yaml.YAMLError: The catalogue cannot be read.
    """
    if not isinstance(designation, str) or not designation.strip():
        raise ValueError("designation must be a nonempty string")
    mesh_area = _positive(mesh_size, "mesh_size")
    label = normalize_designation(designation)
    row = select_row(load_shapes(catalog_path), designation)
    missing = [name for name in _DIMENSIONS if name not in row]
    if missing:
        raise ValueError(f"catalogue row '{label}' lacks {', '.join(missing)}")
    d, bf, tf, tw, k_des = (_positive(row[n], f"{label} {n}") for n in _DIMENSIONS)
    if d <= 2 * tf or bf <= tw or k_des < tf:
        raise ValueError(f"catalogue row '{label}' needs d > 2*tf, bf > tw and k_des >= tf")
    return compute_section_properties("i_section", {
        "d": d * IN_TO_MM, "b": bf * IN_TO_MM, "t_f": tf * IN_TO_MM,
        "t_w": tw * IN_TO_MM, "r": (k_des - tf) * IN_TO_MM,
        "mesh_size": mesh_area, "label": label,
    })
