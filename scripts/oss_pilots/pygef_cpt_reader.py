# Copyright (c) 2026 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
# ABOUTME: Thin wrapper over digitalmodel.geotechnical.gef_cpt, kept for the
# ABOUTME: pilot test and existing callers (#5774, moved in #6964).
"""pygef CPT reader pilot (#5774), now a wrapper over the package module.

The reader lives in :mod:`digitalmodel.geotechnical.gef_cpt` (#6964). See that
module for the column mapping, void handling and area-ratio rules.
"""

from __future__ import annotations

from pathlib import Path

from digitalmodel.geotechnical.gef_cpt import (
    PYGEF_VERSION_TESTED,
    GEFCPTRead as CPTRead,
    read_gef_cpt,
)

__all__ = ["CPTRead", "PYGEF_VERSION_TESTED", "read_cpt_file"]


def read_cpt_file(path: Path | str, *, area_ratio: float | None = None) -> CPTRead:
    """Read one GEF or BRO XML CPT file into ``CPTData`` (see ``read_gef_cpt``)."""
    return read_gef_cpt(path, area_ratio=area_ratio)
