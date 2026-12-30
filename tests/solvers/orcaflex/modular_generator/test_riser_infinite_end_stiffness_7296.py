"""Infinite end bending stiffness in the typed riser (digitalmodel #7296).

The A02 steep-S umbilical ends on the Arch buoy are fixed: the public Orcina
example "A02 Steep S" (``includes/07_lines.yml``) writes their x bending
stiffness as ``Infinity``. ``EndConnection.bending_stiffness`` held only a
finite float, so the umbilical catalogue's ``infinite`` rows had no way into
the modular generator. These tests check that an infinite stiffness is
accepted and emitted as the native ``Infinity`` cell. No OrcaFlex licence is
used.
"""

from __future__ import annotations

import math
from pathlib import Path

import pytest
import yaml
from pydantic import ValidationError

from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec
from digitalmodel.solvers.orcaflex.modular_generator.schema.riser import EndConnection

REPO = Path(__file__).resolve().parents[4]
NATIVE_LINES = REPO / (
    "docs/domains/orcaflex/examples/modular/A02/A02 Steep S/includes/07_lines.yml"
)
CONNECTION_KEY = (
    "Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionAzimuth, "
    "ConnectionDeclination, ConnectionGamma, ConnectionReleaseStage, ConnectionzRelativeTo"
)
NATIVE_STIFFNESS_KEY = "ConnectionxBendingStiffness, ConnectionyBendingStiffness"
EMITTED_STIFFNESS_KEY = (
    "ConnectionxBendingStiffness, ConnectionyBendingStiffness, "
    "ConnectionTwistingStiffness, ConnectionDamping"
)

# Umb line type of A02 Steep S (05_line_types.yml), m, te, kN; values only
# enter the generated line type, not the end rows under test.
UMB = {"name": "Umb", "outer_diameter": 0.2, "inner_diameter": 0,
       "mass_per_length": 0.05, "bending_stiffness": 10, "axial_stiffness": 700000}


def _native(name: str) -> dict:
    lines = yaml.safe_load(NATIVE_LINES.read_text(encoding="utf-8"))["Lines"]
    return next(line for line in lines if line["Name"] == name)


def _end(row: list, kind: str, stiffness: float) -> dict:
    end = {"type": kind, "position": row[1:4], "azimuth": row[4], "declination": row[5],
           "gamma": row[6], "bending_stiffness": stiffness}
    if kind in ("vessel", "buoy"):
        end["name"] = row[0]
    return end


def _spec(lower_end_a_stiffness: float = math.inf) -> dict:
    """FPSO, Arch, Umb upper and Umb lower with the A02 Steep S end rows."""
    upper = _native("Umb upper")[CONNECTION_KEY]
    lower = _native("Umb lower")[CONNECTION_KEY]
    return {
        "metadata": {"name": "infinite_end", "description": "umbilical ends on the arch",
                     "structure": "riser", "operation": "production",
                     "project": "#7296", "version": "1.0"},
        "environment": {"water": {"depth": 100, "density": 1.025},
                        "seabed": {"type": "flat", "stiffness": {"normal": 100, "shear": 100}}},
        "riser": {
            "vessel": {"name": "FPSO", "position": [35, 0, 0], "orientation": [0, 0, 180]},
            "buoys": [{"name": "Arch", "position": [124.215170976777, 14.6379894063767,
                                                     -54.7566205818138],
                       "mass": 99, "moments_of_inertia": [1798, 1559, 1798],
                       "centre_of_mass": [0, 0, -3.5], "volume": 147, "height": 2.8,
                       "centre_of_volume": [0, 0, -3.3], "drag_area": [26, 13, 62],
                       "drag_coefficient": [1.2, 1.1, 0.9],
                       "added_mass_coefficient": [0.7, 0.3, 2.6]}],
            "line_types": [UMB],
            "lines": [
                {"name": "Umb upper",
                 "end_a": _end(upper[0], "vessel", 0),
                 "end_b": _end(upper[1], "buoy", math.inf),
                 "sections": [{"line_type": "Umb", "length": 137, "segment_length": 2.5}]},
                {"name": "Umb lower",
                 "end_a": _end(lower[0], "buoy", lower_end_a_stiffness),
                 "end_b": _end(lower[1], "anchor", math.inf),
                 "sections": [{"line_type": "Umb", "length": 45, "segment_length": 2}],
                 "lay_azimuth": 190},
            ],
        },
    }


def _lines(data: dict, out: Path) -> dict:
    ModularModelGenerator.from_spec(ProjectInputSpec(**data)).generate(out)
    lines = yaml.safe_load((out / "includes" / "07_riser_lines.yml").read_text(encoding="utf-8"))
    return {line["Name"]: line for line in lines["Lines"]}


@pytest.mark.parametrize("name", ["Umb upper", "Umb lower"])
def test_x_bending_stiffness_cells_equal_native_rows(tmp_path, name):
    """Comparator: the native x stiffness column, [0, Infinity] upper, [Infinity, Infinity] lower."""
    emitted = _lines(_spec(), tmp_path / "out")[name][EMITTED_STIFFNESS_KEY]
    native = _native(name)[NATIVE_STIFFNESS_KEY]
    assert [row[0] for row in emitted] == [row[0] for row in native]


def test_infinite_cell_is_the_native_string_not_a_yaml_float(tmp_path):
    """The emitted file carries ``Infinity`` as OrcaFlex writes it, not ``.inf``."""
    _lines(_spec(), tmp_path / "out")
    text = (tmp_path / "out" / "includes" / "07_riser_lines.yml").read_text(encoding="utf-8")
    assert ".inf" not in text
    assert "Infinity" in text


def test_finite_stiffness_is_written_per_degree(tmp_path):
    emitted = _lines(_spec(lower_end_a_stiffness=12.5), tmp_path / "out")["Umb lower"]
    assert emitted[EMITTED_STIFFNESS_KEY][0][0] == pytest.approx(12.5 * math.pi / 180)


def test_infinite_stiffness_with_a_table_is_refused():
    with pytest.raises(ValidationError, match="not both"):
        EndConnection(type="anchor", position=[0, 0, 0], bending_stiffness=math.inf,
                      bending_stiffness_table="Flexjoint")


@pytest.mark.parametrize("bad", [math.nan, -math.inf, -1.0])
def test_nan_and_negative_stiffness_are_refused(bad):
    with pytest.raises(ValidationError):
        EndConnection(type="anchor", position=[0, 0, 0], bending_stiffness=bad)
