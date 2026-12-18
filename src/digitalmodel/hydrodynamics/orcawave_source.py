"""Source record of RAOs read from a native OrcaWave workbook (#1790).

Kept apart from ``models.py``: that file is part of the fingerprint of the
committed ``rao-tabulation`` atlas, whose numbers do not depend on this record.
"""

from __future__ import annotations

from dataclasses import dataclass

from digitalmodel.hydrodynamics.models import RAOData


@dataclass(frozen=True)
class OrcaWaveSource:
    """Native spreadsheet conventions before any conversion to diffraction units."""

    file_name: str
    sha256: str
    rotation_unit: str
    phase_convention: str
    body_name: str
    body_position_m: list[float] | None
    mesh_orientation_deg: list[float] | None


@dataclass
class OrcaWaveRAOData(RAOData):
    """RAOs in the workbook's own units, with the record that says which those are."""

    orcawave_source: OrcaWaveSource | None = None


def orcawave_source_of(rao_data: object) -> OrcaWaveSource | None:
    """The source record, or None for RAOs that did not come from a native workbook."""
    return getattr(rao_data, "orcawave_source", None)
