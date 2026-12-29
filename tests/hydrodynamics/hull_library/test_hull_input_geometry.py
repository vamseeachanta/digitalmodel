"""Box section, opening and engineering input regressions."""

import numpy as np
import pytest

from digitalmodel.hydrodynamics.bemrosetta.models.mesh_models import PanelMesh
from digitalmodel.hydrodynamics.hull_library.column_pontoon_form import (
    ColumnPontoonParameters,
)
from digitalmodel.hydrodynamics.hull_library.deck_plans import build_deck_plans
from digitalmodel.hydrodynamics.hull_library.generic_semi import generic_semi_parameters
from digitalmodel.hydrodynamics.hull_library.hull_surface_brep import profile_point_grid
from digitalmodel.hydrodynamics.hull_library.hull_surface_brep_sampling import (
    reference_section,
    section_arclength_grid,
)
from digitalmodel.hydrodynamics.hull_library.lookup import HullLookup, HullLookupTarget
from digitalmodel.hydrodynamics.hull_library.mesh_cutouts import (
    MoonpoolFootprint,
    cut_moonpool,
)

from .test_catalog_additional import _profile
from .test_mesh_cutouts import box_mesh, volume


@pytest.mark.parametrize("sample", [profile_point_grid, section_arclength_grid])
def test_variable_keel(sample):
    box = _profile()
    box.keel_profile = [(0, 0), (50, 2)]
    with pytest.raises(ValueError, match="keel"):
        sample(box)


@pytest.mark.parametrize("x,z", [(np.nan, [-2]), (10, [np.nan])])
def test_finite_section(x, z):
    with pytest.raises(ValueError):
        reference_section(_profile(), x, z)


def test_scalar_section():
    np.testing.assert_equal(reference_section(_profile(), 10, -2), [5.0])


@pytest.mark.parametrize("bad", [True, np.bool_(True)])
@pytest.mark.parametrize(
    "build",
    [
        lambda v: ColumnPontoonParameters(square_side=6, draft=v),
        lambda v: HullLookup().get_hull_form(HullLookupTarget(50, 12, v)),
        lambda v: generic_semi_parameters(100, 80, v, 2),
        lambda v: build_deck_plans(_profile(), [("Deck", v)], []),
        lambda v: MoonpoolFootprint.rectangle(center=(10, 0), length=v, width=2),
    ],
)
def test_boolean_dimensions(build, bad):
    with pytest.raises(ValueError):
        build(bad)


OPENING = MoonpoolFootprint.rectangle(center=(10, 0), length=4, width=2)


def test_declared_half_must_be_one_sided():
    mesh = box_mesh()
    mesh.symmetry_plane = "y"
    with pytest.raises(ValueError):
        cut_moonpool(mesh, OPENING)


def test_submerged_rim():
    with pytest.raises(ValueError):
        cut_moonpool(box_mesh(), OPENING, waterline=1)


def test_integer_box_half_metre_layers():
    vertices = np.array([[x, y, -4] for y in [-5, -1, 1, 5] for x in [0, 8, 12, 20]])
    faces = [[i, i + 4, i + 5, i + 1] for i in range(12) if i % 4 != 3]
    rim = [0, 1, 2, 3, 7, 11, 15, 14, 13, 12, 8, 4]
    faces.extend([i, j, j + 16, i + 16] for i, j in zip(rim, rim[1:] + rim[:1]))
    mesh = PanelMesh(np.vstack([vertices, vertices + [0, 0, 4]]), np.array(faces))
    result = cut_moonpool(mesh, OPENING, wall_layers=8).mesh
    assert min(result.panel_areas) == 2 * 0.5
    assert volume(result) == pytest.approx((200 - 8) * 4)
