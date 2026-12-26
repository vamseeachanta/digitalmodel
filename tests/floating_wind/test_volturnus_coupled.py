"""Checks for the VolturnUS-S floating frame and radiation workflow."""

import numpy as np
import pytest


def test_single_heading_keeps_frequency_and_heading_axes():
    xr = pytest.importorskip("xarray")
    from digitalmodel.marine_ops.fowt_quasi_static.hydrodynamics import (
        DOFS,
        coefficient_arrays,
    )

    dataset = xr.Dataset(
        coords=dict(
            omega=[0.2, 0.3],
            wave_direction=[0.0],
            influenced_dof=DOFS,
            radiating_dof=DOFS,
        )
    )
    for key in ["added_mass", "radiation_damping"]:
        dataset[key] = (
            ("omega", "influenced_dof", "radiating_dof"),
            np.zeros((2, 6, 6)),
        )
    dataset["excitation_force"] = (
        ("omega", "wave_direction", "influenced_dof"),
        np.ones((2, 1, 6), complex),
    )
    assert coefficient_arrays(dataset)[2].shape == (2, 1, 6)
    single = dataset.isel(omega=[0]).expand_dims(water_depth=[200.0])
    assert [v.shape for v in coefficient_arrays(single)] == [
        (1, 6, 6),
        (1, 6, 6),
        (1, 1, 6),
    ]
    dataset["added_mass"].values[0, 0, 0] = np.nan
    with pytest.raises(ValueError, match="added_mass"):
        coefficient_arrays(dataset)


def test_cantilever_modes_and_static_compliance():
    from digitalmodel.floating_wind.volturnus_structure import beam, reduce_modes

    length, density, ei = 40.0, 700.0, 2.0e10
    mass, stiffness = beam(
        np.full(12, length / 12), np.full(12, density), np.full(12, ei), np.zeros(12)
    )
    shapes, omega = reduce_modes(mass, stiffness)
    exact = np.array([1.87510407, 4.69409113]) ** 2 * np.sqrt(ei / density) / length**2
    np.testing.assert_allclose(omega, exact, rtol=2.0e-5)
    np.testing.assert_array_equal(shapes[:2], 0)
    np.testing.assert_allclose(shapes.T @ mass @ shapes, np.eye(2), atol=1.0e-10)
    np.testing.assert_allclose(
        shapes.T @ stiffness @ shapes, np.diag(omega**2), atol=1.0e-6
    )
    assert np.linalg.inv(stiffness[2:, 2:])[-2, -2] == pytest.approx(
        length**3 / (3 * ei)
    )


def test_rigid_limit_and_reciprocal_coupling():
    from digitalmodel.floating_wind.iea15_orcaflex_spec import load_sources
    from digitalmodel.floating_wind.volturnus_structure import assemble
    from digitalmodel.marine_ops.fowt_quasi_static.response import mass_matrix

    basis, data = load_sources()
    hydro = np.diag([0.0, 0.0, 4.5e6, 2.5e9, 2.5e9, 0.0])
    mooring = np.diag([5.0e4, 5.0e4, 1.0e4, 1.0e8, 1.0e8, 2.0e8])
    model = assemble(basis, data, hydro)
    mass, stiffness = model.mass, model.stiffness.copy()
    stiffness[:6, :6] += mooring
    np.testing.assert_allclose(mass[:6, :6], mass_matrix(basis, "at_tower_top"))
    np.testing.assert_allclose(stiffness[:6, :6], hydro + mooring)
    for matrix in (mass, stiffness):
        assert matrix.shape == (10, 10)
        np.testing.assert_allclose(matrix, matrix.T, atol=1.0e-8)
        np.linalg.cholesky(matrix)
        assert matrix[4, 6] * matrix[3, 8] < 0
        np.testing.assert_array_equal(matrix[0, 8:], 0.0)
    assert mass[0, 6] > 0
    assert stiffness[4, 6] == pytest.approx(-9.81 * mass[0, 6])
    assert model.thrust[4] == 150.0
    assert model.base_inertia[0] == pytest.approx(
        basis["system"]["tower_mass"]["value"] * (56.67354 - 15)
        + basis["system"]["rna_mass"]["value"] * (148.984 - 15),
        rel=2.0e-5,
    )


def test_cummins_release_with_zero_radiation():
    from digitalmodel.floating_wind.volturnus_dynamics import System, decay

    hz = np.linspace(0.005, 0.5, 60)
    zero = np.zeros((60, 6, 6))
    model = System(
        np.eye(6), np.diag(np.arange(1.0, 7.0)), np.eye(6) * 0.02, np.zeros(6)
    )
    panels = dict(hz=hz, added=zero, damping=zero)
    time, x, period = decay(model, panels, 0, 30.0, 0.05)
    expected = 2 * np.pi / np.sqrt(1 - 0.01**2)
    assert period == pytest.approx(expected, rel=0.001)
    assert x[0] == 1.0
    assert abs(x[-1]) < 0.8


def test_rao_complex_dynamic_equilibrium():
    from digitalmodel.floating_wind.volturnus_dynamics import System, operators

    hz = np.linspace(0.01, 0.5, 50)
    ones = np.ones((50, 6))
    matrix = np.tile(np.eye(6), (50, 1, 1))
    hydro = dict(hz=hz, added=matrix, damping=2 * matrix, force=ones * (1 + 2j))
    model = System(np.eye(6), np.eye(6) * 4, np.eye(6), np.zeros(6))
    omega = 2 * np.pi * hz
    np.testing.assert_allclose(
        operators(model, hydro, hz)[:, 0], (1 + 2j) / (4 - 2 * omega**2 - 3j * omega)
    )


def test_passive_radiation_preserves_physical_coupling():
    from digitalmodel.floating_wind.volturnus_dynamics import passive

    positive = np.eye(6)
    positive[0, 4] = positive[4, 0] = 0.25
    negative = positive.copy()
    negative[2, 2] = -0.3
    projected = passive(np.stack([positive, negative]))
    np.testing.assert_allclose(projected[0], positive, atol=1.0e-12)
    assert np.linalg.eigvalsh(projected[1]).min() >= -1.0e-12
    assert negative[2, 2] == -0.3


def test_retardation_constant_band_and_initial_value():
    from digitalmodel.floating_wind.volturnus_dynamics import retardation

    # B rises linearly from zero to 2 in [0, .5] Hz.
    p = dict(hz=np.array([0.25, 0.50]), damping=np.array([np.eye(6), 2 * np.eye(6)]))
    kernel = retardation(p, 0.1, 8)
    np.testing.assert_allclose(kernel[0], 2 * np.eye(6))
    assert kernel[10, 0, 0] == pytest.approx(-8 / np.pi**2, rel=1.0e-6)
    np.testing.assert_array_equal(kernel[-1], 0)


def test_fine_table_replay_at_rated_thrust(monkeypatch):
    """Regression of the case, separate from comparison to published physics."""
    from pathlib import Path

    pytest.importorskip("moorpy")
    from digitalmodel.floating_wind.iea15_orcaflex_spec import load_sources
    from digitalmodel.floating_wind.volturnus_dynamics import (
        linearize,
        sea,
        tower_frequency,
    )
    from digitalmodel.floating_wind.volturnus_structure import assemble

    root = Path(__file__).resolve().parents[2]
    monkeypatch.syspath_prepend(str(root / "scripts/fowt"))
    from volturnus_bem import read_panels

    basis, data = load_sources()
    p = read_panels(root / "docs/domains/floating_wind/volturnus", 2)
    frame = assemble(basis, data, p["stiffness"])
    quiet = linearize(basis, frame, p)
    assert tower_frequency(quiet, p) == pytest.approx(0.50768, abs=1.0e-4)
    thrust = basis["turbine"]["rated_rotor_thrust"]["value"]
    for flexible, expected in [(False, (437.045, 63.608)), (True, (446.050, 66.343))]:
        rated = linearize(basis, frame, p, thrust, flexible)
        assert 22 < rated.mean[0] < 23
        assert rated.stiffness[0, 0] > quiet.stiffness[0, 0]
        moment = sea(rated, frame, p, thrust)
        assert moment.shape == (14400,)
        np.testing.assert_allclose([moment.mean(), moment.std()], expected, atol=0.01)


@pytest.fixture(scope="module")
def case():
    from pathlib import Path
    from scripts.fowt import volturnus_bem as bem
    from digitalmodel.floating_wind.iea15_orcaflex_spec import load_sources
    from digitalmodel.floating_wind.volturnus_structure import assemble

    root = Path(__file__).resolve().parents[2]
    basis, data = load_sources()
    p = bem.read_panels(root / "docs/domains/floating_wind/volturnus", 2)
    return basis, data, p, assemble(basis, data, p["stiffness"])


@pytest.mark.parametrize("bad", [np.nan, None, True, "2", [], 0, -1, np.inf, 1e300])
def test_beam_rejects_invalid_span(bad):
    from digitalmodel.floating_wind.volturnus_structure import beam

    with pytest.raises(ValueError):
        beam([bad], [1], [1], [0])


def test_section_properties_and_fixed_modes():
    from digitalmodel.floating_wind.volturnus_structure import beam, reduce_modes

    for args in [
        ([], [], [], []),
        ([1], [0], [1], [0]),
        ([1], [1], [-1], [0]),
        ([1], [1], [1], [-1]),
    ]:
        with pytest.raises(ValueError):
            beam(*args)
    with pytest.raises(ValueError):
        reduce_modes(np.eye(4), np.diag([0, 0, -1, 2]))


def test_frame_requires_six_hydrostatic_rows(case):
    from digitalmodel.floating_wind.volturnus_structure import assemble

    basis, data, _, _ = case
    with pytest.raises(ValueError):
        assemble(basis, data, np.eye(1))


@pytest.mark.parametrize("bad", [np.nan, None, True, "2", [], -1, np.inf])
def test_load_and_model_selection(case, bad):
    from digitalmodel.floating_wind.volturnus_dynamics import System, linearize, sea

    basis, _, p, frame = case
    with pytest.raises(ValueError, match="thrust"):
        linearize(basis, frame, p, bad)
    with pytest.raises(ValueError, match="thrust"):
        sea(
            System(frame.mass, frame.stiffness, np.eye(10), np.zeros(10)), frame, p, bad
        )
    if bad is not True:
        with pytest.raises(ValueError, match="flexible"):
            linearize(basis, frame, p, flexible=bad)


def test_nonfinite_equilibrium_is_not_convergence(case, monkeypatch):
    from digitalmodel.floating_wind import volturnus_dynamics as d

    basis, _, p, frame = case
    monkeypatch.setattr(d, "mooring_system", lambda basis: None)
    monkeypatch.setattr(d, "forces", lambda *args: np.full(6, np.nan))
    monkeypatch.setattr(d, "stiffness", lambda *args: np.eye(6))
    with pytest.raises(RuntimeError, match="equilibrium"):
        d.linearize(basis, frame, p)


def test_grid_limits_and_invalid_samples(case):
    from digitalmodel.floating_wind.volturnus_dynamics import interpolate, passive

    _, _, p, _ = case
    for i in (0, -1):
        np.testing.assert_allclose(
            interpolate(p, "added", p["hz"][i]), p["added"][i], atol=1e-18
        )
    for hz in (np.nan, [], 0, 1e300):
        with pytest.raises(ValueError):
            interpolate(p, "added", hz)
    with pytest.raises(ValueError):
        interpolate(dict(p, hz=-p["hz"]), "added", -0.1)
    with pytest.raises(ValueError):
        passive(np.ones((1, 1)))


@pytest.mark.parametrize("axis", [-1, 6, True, None, [], 0.5])
def test_release_axis_is_one_coordinate(axis):
    from digitalmodel.floating_wind.volturnus_dynamics import System, decay

    model = System(np.eye(6), np.eye(6), np.zeros((6, 6)), np.zeros(6))
    p = dict(hz=[0.1, 0.5], added=np.zeros((2, 6, 6)), damping=np.zeros((2, 6, 6)))
    with pytest.raises(ValueError, match="axis"):
        decay(model, p, axis, 30, memory=1)


@pytest.mark.parametrize(
    "dt,memory", [(0, 1), (-1, 1), (True, 1), (1, 0), (1, 0.1), (np.inf, 1)]
)
def test_memory_needs_at_least_one_step(case, dt, memory):
    from digitalmodel.floating_wind.volturnus_dynamics import retardation

    with pytest.raises(ValueError):
        retardation(case[2], dt, memory)


def test_sea_uses_only_bins_inside_closed_band(case, monkeypatch):
    from digitalmodel.floating_wind import volturnus_dynamics as d

    _, _, p, frame = case
    model = d.System(frame.mass, frame.stiffness, np.eye(10), np.zeros(10))

    def capture(model, panels, hz):
        assert hz[0] == pytest.approx(2 / 60)
        assert hz[-1] == 0.5
        return np.zeros((len(hz), 10))

    monkeypatch.setattr(d, "operators", capture)
    assert d.sea(model, frame, p, 0, duration=60, seed=0).shape == (240,)


def test_reference_does_not_clip_or_drop_dofs(case, monkeypatch):
    from pathlib import Path

    monkeypatch.syspath_prepend(
        str(Path(__file__).resolve().parents[2] / "scripts/fowt")
    )
    from verify_volturnus import reference, coefficients

    basis, data, p, _ = case
    for hz in ([0.007], [0.007, 0.049, 0.036, 0.036], [np.nan, 0.049, 0.036]):
        with pytest.raises(ValueError):
            reference(basis, data, hz)
        with pytest.raises(ValueError):
            coefficients(p, hz)
    with pytest.raises(ValueError):
        reference(basis, data, [0.1, 0.049, 0.036])
    # Pinned IEA WAMIT .3, heading zero, first finite surge row.
    assert reference(basis, data, [1 / 125.6637, 0.049, 0.036])[0, 2] == pytest.approx(
        1025 * 9.81 * np.hypot(0.123611, 36.98877)
    )


def test_panel_metadata_and_solver_limits(case, monkeypatch, tmp_path):
    from pathlib import Path

    monkeypatch.syspath_prepend(
        str(Path(__file__).resolve().parents[2] / "scripts/fowt")
    )
    import volturnus_bem as bem

    p = case[2]
    args = (tmp_path, 2, p["hz"], p["added"], p["damping"], p["force"])
    with pytest.raises(ValueError, match="seconds"):
        bem.save_panels(*args, np.nan, panel_size=2)
    source = (
        Path(__file__).resolve().parents[2]
        / "docs/domains/floating_wind/volturnus/panels-2.csv"
    )
    (tmp_path / source.name).write_text(
        source.read_text().replace('"volume": ', '"volume": NaN, "old": ')
    )
    with pytest.raises(ValueError, match="volume"):
        bem.read_panels(tmp_path, 2)
    with pytest.raises(ValueError, match="workers"):
        bem.run(tmp_path, 33)
    with pytest.raises(ValueError, match="hz"):
        bem.solve_chunk((2, np.array([np.nan])))


def test_faces_reject_non_numeric_elevation():
    from shapely.geometry import box
    from digitalmodel.marine_ops.fowt_quasi_static.geometry import _horizontal_faces

    for z in [None, np.nan, True, "0"]:
        with pytest.raises(ValueError, match="z"):
            _horizontal_faces(box(0, 0, 1, 1), z, 1, True)
