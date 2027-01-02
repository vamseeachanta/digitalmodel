"""Block B inputs of the F01 Manifold example and the per-axis reader (#7305).

Comparator 1: the held F01 Manifold block files
(``docs/domains/orcaflex/examples/modular/F01/F01 Manifold block``, from
Orcina's F01 "Lowering hydrodynamics" example,
https://www.orcina.com/wp-content/uploads/examples/f/f01/F01%20Lowering%20hydrodynamics.pdf).
Every Block B value that the wave inertia and drag tests use is pinned here
as written in ``includes/08_buoys.yml`` and ``includes/03_environment.yml``.

Comparator 2: ``_hydro_axes`` accepts a list of exactly three real finite
numbers (non-negative where flagged, exponent text such as ``'1e-6'`` read as
a number). ``~`` (None) is accepted only for HydrodynamicMass and
FluidAccelerationForceCoefficient. Each of the three entries is checked.
"""

from __future__ import annotations

import datetime as dt
import math
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.marine_ops.installation.lift_structure_cases import (
    _hydro_axes,
    assembly_lumped_hydrodynamics,
)

ROOT = Path(__file__).resolve().parents[3]
MANIFOLD = ROOT / "docs/domains/orcaflex/examples/modular/F01/F01 Manifold block"


def _block_b():
    buoys = yaml.safe_load((MANIFOLD / "includes/08_buoys.yml").read_text(encoding="utf-8"))
    rows = buoys["6DBuoys"] if isinstance(buoys, dict) else buoys
    return next(b for b in rows if b["Name"] == "Block B")


def test_block_b_inputs_as_held():
    b = _block_b()
    assert (b["BuoyType"], b["Connection"]) == ("Lumped buoy", "Main Buoy")
    assert b["LumpedBuoyAddedMassMethod"] == "Diagonal values"
    assert b["InitialAttitude"] == [0, 0, 0] and b["CentreOfVolume"] == [0, 0, 0]
    assert b["InitialPosition"] == pytest.approx([1.7, -1.8, -1.0], abs=1e-12)
    assert (b["Volume"], b["Height"]) == (8, 4)
    assert b["HydrodynamicMass"] == [None] * 3
    assert b["FluidAccelerationForceCoefficient"] == [None] * 3
    assert b["AddedMassCoefficient"] == [0.68] * 3
    assert b["DragArea"] == [4, 4, 0] and b["DragForceCoefficient"] == [1.15, 1.15, 0]
    env = (MANIFOLD / "includes/03_environment.yml").read_text(encoding="utf-8")
    assert "  Density: 1.025\n" in env and "  WaterDepth: 100\n" in env


def test_block_b_tensors_follow_from_the_held_inputs():
    hydro = assembly_lumped_hydrodynamics(MANIFOLD, "Main Buoy")
    part = next(p for p in hydro["lumped_drag_parts"] if p["name"] == "Block B")
    displaced = 8 * 1025.0  # Volume x density, HydrodynamicMass '~'
    diag = lambda m: [m[i][i] for i in range(3)]  # noqa: E731
    assert diag(part["fluid_inertia_tensor_kg"]) == pytest.approx([1.68 * displaced] * 3)
    assert diag(part["added_mass_tensor_kg"]) == pytest.approx([0.68 * displaced] * 3)
    assert diag(part["cd_area_tensor_m2"]) == pytest.approx([4.6, 4.6, 0.0])
    assert all(part["fluid_inertia_tensor_kg"][i][j] == 0
               for i in range(3) for j in range(3) if i != j)


@pytest.mark.parametrize("bad", [
    True, np.bool_(False), math.nan, math.inf, -math.inf, "one", "", 1 + 2j,
    np.timedelta64(1, "s"), dt.timedelta(seconds=1), dt.datetime(2026, 1, 1),
    dt.date(2026, 1, 1), [1.0],
])
@pytest.mark.parametrize("position", [0, 1, 2])
def test_every_entry_is_validated(bad, position):
    values = [0.5, 0.5, 0.5]
    values[position] = bad
    with pytest.raises((TypeError, ValueError)):
        _hydro_axes({"Name": "P", "AddedMassCoefficient": values}, "AddedMassCoefficient")


@pytest.mark.parametrize("values", [[1.0, 1.0], [1.0] * 4, (1.0, 1.0, 1.0), 1.0, None, "1,1,1"])
def test_three_values_are_required(values):
    with pytest.raises(ValueError, match="three values"):
        _hydro_axes({"Name": "P", "DragArea": values}, "DragArea")


def test_missing_key_and_none_entries():
    assert _hydro_axes({"Name": "P"}, "HydrodynamicInertia", default=0.0) == [0.0] * 3
    with pytest.raises(KeyError):
        _hydro_axes({"Name": "P"}, "DragArea")
    for key in ("HydrodynamicMass", "FluidAccelerationForceCoefficient"):
        assert _hydro_axes({"Name": "P", key: [None, 2, "1e-6"]}, key) == [None, 2.0, 1e-6]
    with pytest.raises(ValueError, match="does not support"):
        _hydro_axes({"Name": "P", "AddedMassCoefficient": [1, None, 1]}, "AddedMassCoefficient")


def test_nonnegative_flag_refuses_a_negative_third_entry():
    assert _hydro_axes({"Name": "P", "DragArea": [0, 0, 0]}, "DragArea", nonnegative=True)
    with pytest.raises(ValueError):
        _hydro_axes({"Name": "P", "DragArea": [1, 1, -1e-9]}, "DragArea", nonnegative=True)
    assert _hydro_axes({"Name": "P", "CentreOfVolume": [0, 0, -1]}, "CentreOfVolume")[2] == -1
