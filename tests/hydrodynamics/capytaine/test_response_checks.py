"""Synthetic response, coefficient, and screening checks in SI units."""

import numpy as np
import pytest
import xarray as xr

from digitalmodel.hydrodynamics.capytaine import (
    BEMResult,
    BodyConfig,
    CapytaineSolver,
    MeshConfig,
    WaveConditions,
    added_mass_table,
    compute_rao_manual,
    plot_added_mass_damping,
    plot_rao,
)
from digitalmodel.hydrodynamics.capytaine.lid import merge_lid_cells
from digitalmodel.hydrodynamics.capytaine.mean_drift import _diagonal
from digitalmodel.hydrodynamics.capytaine.screening import (
    normalised_difference,
    rigid_body_mass_matrix,
)
from digitalmodel.hydrodynamics.capytaine.screening_io import diffraction_results


def roll(dtype):
    bem = BEMResult(
        omegas=np.array([1], dtype=dtype),
        periods=np.array([2 * np.pi]),
        headings=np.array([0.0]),
        dof_names=["Roll"],
        added_mass=np.array([[[200.0]]]),
        radiation_damping=np.zeros((1, 1, 1)),
        excitation_force=np.array([[[100.0]]]),
    )
    return compute_rao_manual(bem, np.array([[800.0]]), np.array([[2000.0]]))


def test_unsigned():
    result = roll(np.uint32)
    assert (
        result.omegas.dtype.kind == "f"
    )  # unsigned negation wraps under weak promotion
    assert result.rao_amplitude.item() == pytest.approx(100 / (2000 - 800 - 200))


def test_roll_plot():
    import matplotlib.pyplot as plt

    figure = plot_rao(roll(float))
    try:
        assert figure.axes[0].lines[0].get_ydata()[0] == pytest.approx(
            0.1 * 180 / np.pi
        )
    finally:
        plt.close(figure)


def test_units():
    import matplotlib.pyplot as plt

    names = ["Surge", "Roll"]
    coeff = xr.DataArray(
        np.full((1, 2, 2), 200.0),
        dims=["omega", "radiating_dof", "influenced_dof"],
        coords={"radiating_dof": names, "influenced_dof": names},
    )
    bem = BEMResult(
        dataset=xr.Dataset({"added_mass": coeff, "radiation_damping": coeff}),
        dof_names=names,
        periods=np.array([2 * np.pi]),
    )
    assert "kg·m²" in added_mass_table(bem, ("Roll", "Roll"))
    assert "(kg·m)" in added_mass_table(bem, ("Surge", "Roll"))
    figure = plot_added_mass_damping(bem, ["Roll"])
    try:
        assert "kg·m²" in figure.axes[0].get_ylabel()
        assert "N·m·s/rad" in figure.axes[1].get_ylabel()
    finally:
        plt.close(figure)


def test_lid_union():
    """A shared edge splits the grid at x=1 without trimming the wider panel."""
    cpt = pytest.importorskip("capytaine")
    vertices = np.array(
        [[0.0, 0, 0], [0, 1, 0], [2, 1, 0], [2, 0, 0], [0, 2, 0], [1, 2, 0], [1, 1, 0]]
    )
    mesh = cpt.Mesh(vertices, np.array([[0, 1, 2, 3], [1, 4, 5, 6]]))
    # The 2 m × 1 m base and 1 m × 1 m tab share an edge of zero area.
    np.testing.assert_allclose(sorted(mesh.faces_areas), [1.0, 2.0])
    merged = merge_lid_cells(mesh, maximum_edge=2.0)
    assert merged.faces_areas.sum() == pytest.approx(3.0)

    # At a 1 m edge limit the three occupied squares exclude the top right.
    split = merge_lid_cells(mesh, maximum_edge=1.0)
    np.testing.assert_allclose(split.faces_areas, [1.0, 1.0, 1.0])
    assert sorted(map(tuple, split.faces_centers)) == [
        (0.5, 0.5, 0.0), (0.5, 1.5, 0.0), (1.5, 0.5, 0.0),
    ]


def drift():
    return xr.DataArray(
        np.array([[[[0.0], [100.0]], [[10.0], [0.0]]]]),
        coords={
            "omega": [1.0],
            "wave_direction": [0.0, np.pi / 2],
            "other_wave_direction": [np.pi / 2, 0.0],
            "influenced_dof": ["Surge"],
        },
    )


@pytest.mark.parametrize("heading", [np.pi, np.nan])
def test_unmatched_heading(heading):
    with pytest.raises(ValueError):
        _diagonal(drift(), [1], [heading])


def test_drift_direction_order():
    np.testing.assert_array_equal(
        _diagonal(drift(), [1], [0.0, np.pi / 2])[0, :, 0], [100, 10]
    )


def test_complex_difference():
    assert normalised_difference(np.array([1 + 1j]), np.array([1 + 0j])).item() == 100j


@pytest.mark.parametrize(
    "tensor", [np.diag([500, 500, -10]), np.diag([1, 1, 3]), np.tri(3)]
)
def test_inertia(tensor):
    with pytest.raises(ValueError):
        rigid_body_mass_matrix(1000, [0, 0, 0], tensor)


@pytest.mark.parametrize(
    "kw",
    [
        {"rho": True},
        {"omegas": [True]},
        {"water_depth": None},
        {"rho": "1025"},
        {"periods": [True]},
        {"g": True},
        {"headings": [False]},
    ],
)
def test_wave_inputs(kw):
    if "periods" not in kw:
        kw.setdefault("omegas", [1.0])
    solver = CapytaineSolver(
        BodyConfig(mesh=MeshConfig(predefined_shape="sphere")), WaveConditions(**kw)
    )
    valid, errors = solver.validate_inputs()
    assert not valid and errors


@pytest.fixture
def exported():
    names = ["Roll", "Sway", "Heave", "Surge", "Pitch", "Yaw"]
    a = np.diag([400.0, 200, 300, 100, 500, 600])
    a[0, 3] = a[3, 0] = 20
    bem = BEMResult(
        omegas=np.array([1.0]),
        headings=np.array([0.0]),
        dof_names=names,
        added_mass=a[None],
        radiation_damping=a[None] / 10,
        body_name="test",
        water_depth=100.0,
    )
    hydro = dict(
        displacement_volume=1.0,
        mass=1025.0,
        centre_of_gravity=[0, 0, -1],
        centre_of_buoyancy=[0, 0, -0.5],
        waterplane_area=1.0,
        stiffness_matrix=np.eye(6),
    )
    return diffraction_results(
        bem, np.array([[[0.01, 0, 0, 1, 0, 0]]]), hydro, "2026-12-26"
    )


def test_response_order(exported):
    assert exported.raos.roll.magnitude.item() == pytest.approx(0.01 * 180 / np.pi)
    assert exported.raos.surge.magnitude.item() == 1


def test_matrix_order(exported):
    a = exported.added_mass.matrices[0].matrix
    assert list(a[0]) == [100, 0, 0, 20, 0, 0]
    assert list(exported.damping.matrices[0].matrix[:, 0]) == [10, 0, 0, 2, 0, 0]


@pytest.mark.parametrize("field", ["omegas", "periods", "headings"])
@pytest.mark.parametrize("mask", [[True, True], [True, False]])
def test_missing_wave_observations(field, mask):
    values = np.ma.array([1.0, 2.0], mask=mask)
    kwargs = {field: values}
    if field == "headings":
        kwargs["omegas"] = [1.0]
    waves = WaveConditions(**kwargs)
    body = BodyConfig(mesh=MeshConfig(predefined_shape="sphere"))
    valid, errors = CapytaineSolver(body, waves).validate_inputs()
    assert not valid and errors
    if field != "headings":
        with pytest.raises(ValueError):
            _ = waves.omega_array
        with pytest.raises(ValueError):
            _ = waves.period_array


def test_wave_scalar_and_vector_domains():
    body = BodyConfig(mesh=MeshConfig(predefined_shape="sphere"))
    waves = WaveConditions(periods=np.ma.array([1, 2], dtype=np.int32, mask=False),
                           headings=np.int32(-1), rho=np.int32(1025), g=np.int32(10))
    assert CapytaineSolver(body, waves).validate_inputs() == (True, [])
    np.testing.assert_allclose(waves.omega_array, [2 * np.pi, np.pi])
    for bad in (np.timedelta64(1, "s"), np.datetime64("2020-01-01"), True,
                np.bool_(True), np.ma.masked, np.nan, None, 1j, "1", "bad"):
        for field in ("omegas", "periods", "headings", "water_depth", "rho", "g"):
            kwargs = {} if field == "periods" else {"omegas": [1]}
            kwargs[field] = [1, bad] if field in ("omegas", "periods", "headings") else bad
            solver = CapytaineSolver(body, WaveConditions(**kwargs))
            valid, errors = solver.validate_inputs()
            assert not valid and errors, (field, bad)
