# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Dispatch, optional dependencies and shared geometry invariants."""

import builtins
import datetime
import math

import numpy as np
import pytest

from digitalmodel.cad import CadReadError, GeometryEntity, UnitsError, read_cad
from digitalmodel.cad.models import UnitDecision, normalized_geometry
from digitalmodel.cad.units import resolve_units


@pytest.mark.parametrize("suffix", ["step", "stp", "iges", "igs"])
def test_empty_kernel_files_are_refused(tmp_path, suffix):
    path = tmp_path / f"synthetic.{suffix}"
    path.touch()
    with pytest.raises(CadReadError, match="empty"):
        read_cad(path, units="m")


def test_unrecognised_format(tmp_path):
    path = tmp_path / "synthetic.unknown"
    path.touch()
    with pytest.raises(CadReadError, match="Unsupported format"):
        read_cad(path, units="m")


@pytest.mark.parametrize("is_directory", [False, True])
def test_missing_or_directory_input(tmp_path, is_directory):
    path = tmp_path if is_directory else tmp_path / "absent.dxf"
    with pytest.raises(CadReadError, match="regular file"):
        read_cad(path)


@pytest.mark.parametrize(
    ("suffix", "dependency", "extra"),
    [("dxf", "ezdxf", "drawings"), ("stl", "meshio", "mesh"), ("step", "OCP", "cad")],
)
def test_missing_dependency_has_actionable_error(
    tmp_path, monkeypatch, suffix, dependency, extra
):
    path = tmp_path / f"synthetic.{suffix}"
    path.write_bytes(b"invalid content")
    actual_import = builtins.__import__

    def missing(name, *args, **kwargs):
        if name.split(".")[0] == dependency:
            raise ModuleNotFoundError(name)
        return actual_import(name, *args, **kwargs)

    monkeypatch.setattr(builtins, "__import__", missing)
    with pytest.raises(ImportError, match=rf"digitalmodel\[{extra}\]"):
        read_cad(path, units="m")


def test_invalid_units_fail_before_loading_reader(tmp_path):
    path = tmp_path / "synthetic.dxf"
    path.touch()
    with pytest.raises(UnitsError, match="Unsupported"):
        read_cad(path, units="guess")


def test_scale_overflow_is_refused():
    """Non-finite input is rejected; no geometric size acceptance limit is used."""
    with pytest.raises(CadReadError, match="finite"):
        normalized_geometry(
            [(math.inf, 0, 0)],
            [GeometryEntity("point", (0,))],
            resolve_units("m", None),
            "dxf",
        )


@pytest.mark.parametrize("indices", [(-1,), (1,), ()])
def test_invalid_connectivity_is_refused(indices):
    with pytest.raises(CadReadError, match="indices"):
        normalized_geometry(
            [(0, 0, 0)],
            [GeometryEntity("point", indices)],
            resolve_units("m", None),
            "dxf",
        )


# Coordinate domain of normalized_geometry: each coordinate is a finite real
# scalar (Python or NumPy int/float, Decimal, Fraction), checked with
# digitalmodel.common.validate.finite; every refusal is a CadReadError
# (#7489 after-merge read).
_BAD_COORDINATES = [
    pytest.param(True, id="bool"),
    pytest.param(np.bool_(True), id="numpy-bool"),
    pytest.param("1", id="numeric-text"),
    pytest.param("abc", id="malformed-text"),
    pytest.param(None, id="none"),
    pytest.param(math.nan, id="nan"),
    pytest.param(np.float64("nan"), id="numpy-nan"),
    pytest.param(1 + 0j, id="complex"),
    pytest.param(np.complex128(1), id="numpy-complex"),
    pytest.param(np.timedelta64(1, "s"), id="numpy-timedelta"),
    pytest.param(np.datetime64("2026-01-01"), id="numpy-datetime"),
    pytest.param(datetime.timedelta(seconds=1), id="timedelta"),
    pytest.param(datetime.datetime(2026, 1, 1), id="datetime"),
    pytest.param(np.ma.masked, id="masked"),
]


@pytest.mark.parametrize("bad", _BAD_COORDINATES)
@pytest.mark.parametrize("axis", [0, 2])
def test_wrong_type_coordinate_is_refused(bad, axis):
    point = [0.0, 0.0, 0.0]
    point[axis] = bad
    with pytest.raises(CadReadError, match="coordinate"):
        normalized_geometry(
            [tuple(point), (1.0, 0.0, 0.0)],
            [GeometryEntity("line", (0, 1))],
            resolve_units("m", None),
            "dxf",
        )


@pytest.mark.parametrize("point", [(0.0, 0.0), 1.0, None, (0.0, 0.0, 0.0, 0.0)])
def test_point_that_is_not_a_triple_is_refused(point):
    with pytest.raises(CadReadError, match="triple"):
        normalized_geometry(
            [point],
            [GeometryEntity("point", (0,))],
            resolve_units("m", None),
            "dxf",
        )


@pytest.mark.parametrize("index", [True, np.bool_(False), 0.0, "0", None, np.timedelta64(0)])
def test_wrong_type_index_is_refused(index):
    with pytest.raises(CadReadError, match="indices"):
        normalized_geometry(
            [(0.0, 0.0, 0.0)],
            [GeometryEntity("point", (index,))],
            resolve_units("m", None),
            "dxf",
        )


def test_numpy_real_coordinates_and_indices_are_accepted():
    """NumPy integers and floats are real scalars and stay accepted."""
    from decimal import Decimal
    from fractions import Fraction

    geometry = normalized_geometry(
        [(np.int64(1), np.float32(0.5), Decimal("2")), (Fraction(1, 4), -3, 0.0)],
        [GeometryEntity("line", (np.int64(0), np.uint8(1)))],
        resolve_units("mm", None),
        "dxf",
    )
    # 1 mm = 0.001 m; 0.5 mm = 0.0005 m; 2 mm = 0.002 m; 0.25 mm = 0.00025 m.
    assert geometry.points == ((0.001, 0.0005, 0.002), (0.00025, -0.003, 0.0))
    assert all(type(v) is float for p in geometry.points for v in p)


@pytest.mark.parametrize("scale", [0.0, -1.0, math.nan, True, "1", None])
def test_scale_outside_domain_is_refused(scale):
    """metres_per_unit must be finite and positive (validate.positive)."""
    with pytest.raises(CadReadError, match="metres_per_unit"):
        normalized_geometry(
            [(1.0, 0.0, 0.0)],
            [GeometryEntity("point", (0,))],
            UnitDecision("m", scale, "file"),
            "dxf",
        )
