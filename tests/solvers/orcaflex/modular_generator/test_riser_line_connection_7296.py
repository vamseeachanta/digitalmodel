"""Line-to-line end connections in the typed riser (digitalmodel #7296).

The A02 steep-S umbilical arch is held down by two chain tethers, and each
tether's free End A hangs from two chain bridles whose End B connects to the
tether's End A. The typed riser could only connect a line end to a vessel,
an anchor, a fixed point or a buoy. These tests cover the new ``type: line``
end, checked against the "Bridle NE" connection rows of the public Orcina
example "A02 Steep S" (``includes/07_lines.yml``). No OrcaFlex licence is used.
"""

from __future__ import annotations

from pathlib import Path

import pytest
import yaml
from pydantic import ValidationError

from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec

REPO = Path(__file__).resolve().parents[4]
NATIVE_LINES = REPO / (
    "docs/domains/orcaflex/examples/modular/A02/A02 Steep S/includes/07_lines.yml"
)
CONNECTION_KEY = (
    "Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionAzimuth, "
    "ConnectionDeclination, ConnectionGamma, ConnectionReleaseStage, ConnectionzRelativeTo"
)

# 2" chain line type of A02 Steep S (05_line_types.yml), m, te, kN.
CHAIN = {"name": "chain_2in", "outer_diameter": 0.0945, "inner_diameter": 0,
         "mass_per_length": 0.05475, "bending_stiffness": 0, "axial_stiffness": 252500,
         "torsional_stiffness": 0, "drag_coefficient": 2.6, "added_mass_coefficient": 1}


def _native(name: str) -> dict:
    lines = yaml.safe_load(NATIVE_LINES.read_text(encoding="utf-8"))["Lines"]
    return next(line for line in lines if line["Name"] == name)


def _spec(bridle_end_b: dict) -> dict:
    """Arch buoy, tether E and bridle NE with the A02 Steep S connection values."""
    tether = _native("Tether E")[CONNECTION_KEY]
    bridle = _native("Bridle NE")[CONNECTION_KEY]
    return {
        "metadata": {"name": "line_connection", "description": "bridle on a tether",
                     "structure": "riser", "operation": "production",
                     "project": "#7296", "version": "1.0"},
        "environment": {"water": {"depth": 100, "density": 1.025},
                        "seabed": {"type": "flat", "stiffness": {"normal": 100, "shear": 100}}},
        "riser": {
            "vessel": {"name": "FPSO", "position": [0, 0, 0]},
            "buoys": [{"name": "Arch", "position": [124.215170976777, 14.6379894063767,
                                                     -54.7566205818138],
                       "mass": 99, "moments_of_inertia": [1798, 1559, 1798],
                       "centre_of_mass": [0, 0, -3.5], "volume": 147, "height": 2.8,
                       "centre_of_volume": [0, 0, -3.3], "drag_area": [26, 13, 62],
                       "drag_coefficient": [1.2, 1.1, 0.9],
                       "added_mass_coefficient": [0.7, 0.3, 2.6]}],
            "line_types": [CHAIN],
            "lines": [
                {"name": "Tether E",
                 "end_a": {"type": "free", "position": tether[0][1:4],
                           "azimuth": tether[0][4], "declination": tether[0][5]},
                 "end_b": {"type": "anchor", "position": tether[1][1:4],
                           "azimuth": tether[1][4], "declination": tether[1][5]},
                 "sections": [{"line_type": "chain_2in", "length": 32, "segment_length": 1}]},
                {"name": "Bridle NE",
                 "end_a": {"type": "buoy", "name": "Arch", "position": bridle[0][1:4],
                           "azimuth": bridle[0][4], "declination": bridle[0][5]},
                 "end_b": bridle_end_b,
                 "sections": [{"line_type": "chain_2in", "length": 7.38,
                               "segment_length": 2.5}]},
            ],
        },
    }


def _bridle_end_b() -> dict:
    row = _native("Bridle NE")[CONNECTION_KEY][1]
    return {"type": "line", "name": row[0], "position": row[1:4], "azimuth": row[4],
            "declination": row[5], "gamma": row[6], "z_relative_to": row[8]}


def _lines(data: dict, out: Path) -> dict:
    ModularModelGenerator.from_spec(ProjectInputSpec(**data)).generate(out)
    lines = yaml.safe_load((out / "includes" / "07_riser_lines.yml").read_text(encoding="utf-8"))
    return {line["Name"]: line for line in lines["Lines"]}


def test_line_end_row_equals_native_bridle_row(tmp_path):
    """Comparator: Bridle NE End B in A02 Steep S, ['Tether E', 0, 0, 0, ...,  'End A']."""
    lines = _lines(_spec(_bridle_end_b()), tmp_path / "out")
    native = _native("Bridle NE")[CONNECTION_KEY]
    emitted = lines["Bridle NE"][CONNECTION_KEY]
    assert emitted[1] == native[1]
    assert emitted[1][0] == "Tether E" and emitted[1][8] == "End A"


def test_other_ends_keep_eight_columns(tmp_path):
    """Ends that are not line connections are unchanged (no zRelativeTo cell)."""
    lines = _lines(_spec(_bridle_end_b()), tmp_path / "out")
    assert len(lines["Bridle NE"][CONNECTION_KEY][0]) == 8
    assert lines["Bridle NE"][CONNECTION_KEY][0][0] == "Arch"
    assert all(len(row) == 8 for row in lines["Tether E"][CONNECTION_KEY])


def test_line_end_needs_a_name_and_an_end():
    with pytest.raises(ValidationError, match="requires 'name'"):
        ProjectInputSpec(**_spec({**_bridle_end_b(), "name": None}))
    with pytest.raises(ValidationError, match="z_relative_to"):
        ProjectInputSpec(**_spec({**_bridle_end_b(), "z_relative_to": "Middle"}))
    with pytest.raises(ValidationError, match="z_relative_to"):
        ProjectInputSpec(**_spec({k: v for k, v in _bridle_end_b().items()
                                  if k != "z_relative_to"}))


def test_z_relative_to_only_on_line_ends():
    end = {"type": "anchor", "position": [0, 0, 0], "z_relative_to": "End A"}
    with pytest.raises(ValidationError, match="z_relative_to"):
        ProjectInputSpec(**_spec({**end}))


def test_line_end_names_a_defined_other_line():
    with pytest.raises(ValidationError, match="not a riser line"):
        ProjectInputSpec(**_spec({**_bridle_end_b(), "name": "Tether X"}))
    with pytest.raises(ValidationError, match="itself"):
        ProjectInputSpec(**_spec({**_bridle_end_b(), "name": "Bridle NE"}))
