"""Issue #6746: draft datum and normal tolerance of validate_scaled_mesh."""

from datetime import datetime, timedelta
from types import SimpleNamespace

import numpy as np
import pytest

from digitalmodel.hydrodynamics.bemrosetta.models.mesh_models import (
    MeshFormat,
    PanelMesh,
)
from digitalmodel.hydrodynamics.hull_library.mesh_scaler import (
    ScaleDimensions,
    validate_scaled_mesh,
)

DIMS = ScaleDimensions(length_m=100.0, beam_m=20.0, draft_m=5.0)


def _box(z_low: float, z_high: float) -> PanelMesh:
    """Closed box L = 100 m, B = 20 m, outward normals, z in [z_low, z_high]."""
    x = (0.0, 100.0)
    y = (-10.0, 10.0)
    v = np.array(
        [[x[i], y[j], (z_low, z_high)[k]] for k in (0, 1) for j in (0, 1) for i in (0, 1)],
        dtype=np.float64,
    )
    # vertex index = i + 2 j + 4 k; each face ordered for an outward normal
    panels = np.array(
        [
            [0, 2, 3, 1],  # bottom, -z
            [4, 5, 7, 6],  # top, +z
            [0, 1, 5, 4],  # y = -10, -y
            [2, 6, 7, 3],  # y = +10, +y
            [0, 4, 6, 2],  # x = 0, -x
            [1, 3, 7, 5],  # x = 100, +x
        ],
        dtype=np.int32,
    )
    return PanelMesh(vertices=v, panels=panels, name="box", format_origin=MeshFormat.GDF)


def test_keel_at_zero_with_supplied_waterline_measures_draft():
    """Counterexample of #6746: keel at z = 0, waterline at z = 5 m."""
    v = validate_scaled_mesh(_box(0.0, 8.0), DIMS, waterline_z=5.0)
    assert v["actual_dims"]["draft_m"] == pytest.approx(5.0)
    assert v["bounding_box_ok"] is True


def test_default_waterline_is_z_zero():
    v = validate_scaled_mesh(_box(-5.0, 3.0), DIMS)
    assert v["actual_dims"]["draft_m"] == pytest.approx(5.0)
    assert v["bounding_box_ok"] is True
    # Keel at z = 0 and default datum: draft 0, not a pass (documented).
    v0 = validate_scaled_mesh(_box(0.0, 8.0), DIMS)
    assert v0["actual_dims"]["draft_m"] == 0.0
    assert v0["bounding_box_ok"] is False


@pytest.mark.parametrize("wl", [np.int32(5), np.float32(5.0), np.array(5.0), 5])
def test_numpy_and_int_waterline_accepted(wl):
    v = validate_scaled_mesh(_box(0.0, 8.0), DIMS, waterline_z=wl)
    assert v["actual_dims"]["draft_m"] == pytest.approx(5.0)


@pytest.mark.parametrize(
    "bad",
    [
        True,
        np.bool_(True),
        None,
        float("nan"),
        float("inf"),
        1 + 0j,
        "5.0",
        timedelta(seconds=5),
        datetime(2026, 1, 1),
        np.ma.masked,
    ],
)
def test_bad_waterline_refused(bad):
    with pytest.raises((TypeError, ValueError), match="waterline_z must"):
        validate_scaled_mesh(_box(0.0, 8.0), DIMS, waterline_z=bad)


@pytest.mark.parametrize("bad", [None, "mesh", 5.0])
def test_non_mesh_refused(bad):
    with pytest.raises(TypeError, match="mesh must be a PanelMesh"):
        validate_scaled_mesh(bad, DIMS)


@pytest.mark.parametrize(
    "bad", [True, np.bool_(True), None, 1 + 0j, "5", timedelta(1), datetime(2026, 1, 1)]
)
def test_bad_target_field_refused(bad):
    target = SimpleNamespace(length_m=100.0, beam_m=20.0, draft_m=bad)
    with pytest.raises((TypeError, ValueError), match="target_dims.draft_m must"):
        validate_scaled_mesh(_box(-5.0, 3.0), target)


def test_nan_target_field_is_not_a_pass():
    target = SimpleNamespace(length_m=100.0, beam_m=20.0, draft_m=float("nan"))
    assert validate_scaled_mesh(_box(-5.0, 3.0), target)["bounding_box_ok"] is False


def test_in_plane_normal_within_tolerance_passes():
    """Docstring states the -1e-6 tolerance: dot = 0 counts as outward."""
    # One panel whose centre equals the mesh centroid: radial = 0, dot = 0.
    v = np.array([[0, 0, 0], [1, 0, 0], [1, 1, 0], [0, 1, 0]], dtype=np.float64)
    mesh = PanelMesh(
        vertices=v,
        panels=np.array([[0, 1, 2, 3]], dtype=np.int32),
        name="flat",
        format_origin=MeshFormat.GDF,
    )
    out = validate_scaled_mesh(mesh, ScaleDimensions(1.0, 1.0, 1.0))
    assert out["normals_consistent"] is True
    assert "-1e-6" in validate_scaled_mesh.__doc__
    assert "waterline_z" in validate_scaled_mesh.__doc__


# --- Follow-up to #6847: draft is signed depth below the waterline ---------


def test_waterline_below_keel_is_negative_draft_and_fails():
    """Keel at z = 0, waterline given as -5 (sign slip): hull 5 m above water."""
    v = validate_scaled_mesh(_box(0.0, 8.0), DIMS, waterline_z=-5.0)
    # draft = waterline_z - z_min = -5 - 0 = -5
    assert v["actual_dims"]["draft_m"] == pytest.approx(-5.0)
    assert v["bounding_box_ok"] is False


def test_hull_above_default_datum_is_negative_draft_and_fails():
    """Hull wholly above z = 0 (z in [5, 13]): draft = 0 - 5 = -5, fails."""
    v = validate_scaled_mesh(_box(5.0, 13.0), DIMS)
    assert v["actual_dims"]["draft_m"] == pytest.approx(-5.0)
    assert v["bounding_box_ok"] is False


@pytest.mark.parametrize(
    "wl, expected",
    [
        (np.int64(-5), -5.0),
        (np.int32(-5), -5.0),
        (np.int8(-5), -5.0),
        (np.uint8(5), 5.0),
        (np.float32(-5.0), -5.0),
        (np.array(-5), -5.0),
    ],
)
def test_numpy_integer_waterline_signed(wl, expected):
    v = validate_scaled_mesh(_box(0.0, 8.0), DIMS, waterline_z=wl)
    assert v["actual_dims"]["draft_m"] == pytest.approx(expected)
    assert v["bounding_box_ok"] is (expected > 0)


def test_waterline_at_keel_is_zero_draft_and_fails():
    v = validate_scaled_mesh(_box(-5.0, 3.0), DIMS, waterline_z=-5.0)
    assert v["actual_dims"]["draft_m"] == 0.0
    assert v["bounding_box_ok"] is False


def test_nan_keel_vertex_is_not_a_pass():
    mesh = _box(0.0, 8.0)
    mesh.vertices[0, 2] = np.nan
    v = validate_scaled_mesh(mesh, DIMS, waterline_z=5.0)
    assert np.isnan(v["actual_dims"]["draft_m"])
    assert v["bounding_box_ok"] is False


def test_all_z_missing_is_not_a_pass():
    """A fully missing z column (all NaN) gives NaN draft and no pass."""
    mesh = _box(0.0, 8.0)
    mesh.vertices[:, 2] = np.nan
    v = validate_scaled_mesh(mesh, DIMS, waterline_z=5.0)
    assert np.isnan(v["actual_dims"]["draft_m"])
    assert v["bounding_box_ok"] is False


def test_huge_int_target_field_refused_as_documented():
    target = SimpleNamespace(length_m=100.0, beam_m=20.0, draft_m=10**400)
    with pytest.raises(ValueError, match="target_dims.draft_m must fit in a float"):
        validate_scaled_mesh(_box(-5.0, 3.0), target)
    doc = validate_scaled_mesh.__doc__
    assert "too large for a float" in doc


def test_docstring_states_signed_draft():
    doc = validate_scaled_mesh.__doc__
    assert "waterline_z - z_min" in doc
    assert "abs(z_min" not in doc
