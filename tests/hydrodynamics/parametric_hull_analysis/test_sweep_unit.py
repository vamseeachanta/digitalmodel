"""Sweep orchestration without a solver: hull parameters and the mesh file format."""
from types import SimpleNamespace

import numpy as np
import pytest

from digitalmodel.hydrodynamics import capytaine as capytaine_package
from digitalmodel.hydrodynamics.capytaine.mesh_adapter import _load_mesh_file
from digitalmodel.hydrodynamics.capytaine.models import MeshFormat
from digitalmodel.hydrodynamics.hull_library import HullCatalog
from digitalmodel.hydrodynamics.hull_library.parametric_form import (
    MonohullFormParameters,
    generate_profile,
)
from digitalmodel.hydrodynamics.hull_library.parametric_hull import ParametricRange
from digitalmodel.hydrodynamics.parametric_hull_analysis.models import SweepConfig
from digitalmodel.hydrodynamics.parametric_hull_analysis.sweep import (
    run_parametric_sweep,
    sweep_to_dataframe,
)


def wigley_catalog():
    catalog = HullCatalog()
    catalog.register_hull(generate_profile(MonohullFormParameters(
        length_bp=50.0, beam=7.5, draft=3.0, depth=5.0, cb=4 / 9, wigley=True,
        parallel_midbody_fraction=0, bilge_radius_fraction=0), name="wigley"))
    return catalog


@pytest.fixture
def without_solver(monkeypatch):
    """Replace the solve and the RAO step; meshes are still generated and written."""
    def rao(result):
        return SimpleNamespace(
            omegas=np.array([0.5, 1.0]), headings=np.array([np.pi]),
            rao_amplitude=np.ones((2, 1, 6)), rao_phase=np.zeros((2, 1, 6)),
            dof_names=["Surge", "Sway", "Heave", "Roll", "Pitch", "Yaw"])

    monkeypatch.setattr(capytaine_package, "run_bem_analysis", lambda *a, **k: object())
    monkeypatch.setattr(capytaine_package, "compute_rao", rao)


def test_hull_parameters_keep_their_names_and_full_precision(without_solver, tmp_path):
    """Two scale factors must not collapse into one 'scale' entry."""
    config = SweepConfig(
        base_hull_id="wigley", target_panels=300, water_depth=200.0,
        ranges={"length_scale": ParametricRange(min=1.0, max=2.0, steps=4),
                "beam_scale": ParametricRange(min=1.0, max=1.25, steps=2)},
        fixed_params={"draft_scale": 1.1})
    results, database = run_parametric_sweep(config, wigley_catalog(), tmp_path)
    expected = [(length, beam) for length in np.linspace(1.0, 2.0, 4) for beam in (1.0, 1.25)]
    assert [(r.hull_params["length_scale"], r.hull_params["beam_scale"]) for r in results] == expected
    for result in results:
        assert set(result.hull_params) == {"length_scale", "beam_scale", "draft_scale"}
        assert result.length_bp == pytest.approx(50.0 * result.hull_params["length_scale"])
        assert result.beam == pytest.approx(7.5 * result.hull_params["beam_scale"])
        assert result.draft == pytest.approx(3.3)
    columns = set(sweep_to_dataframe(results).columns)
    assert {"param_length_scale", "param_beam_scale", "param_draft_scale"} <= columns


@pytest.mark.parametrize("name", ["hull.gdf", "hull__length_scale=1.5.gdf"])
def test_mesh_format_comes_from_the_extension(name, tmp_path):
    """Capytaine cannot infer a format from a name that holds a second dot."""
    path = tmp_path / name
    path.write_text("mesh")
    calls = []
    solver = SimpleNamespace(load_mesh=lambda path, file_format=None: calls.append(
        (path, file_format)) or "mesh")
    assert _load_mesh_file(solver, path, MeshFormat.GDF) == "mesh"
    assert calls == [(str(path), ".gdf")]


def test_close_draft_scales_preserved(without_solver, tmp_path):
    config = SweepConfig(
        base_hull_id="wigley", target_panels=300, water_depth=200,
        ranges={"draft_scale": ParametricRange(min=1, max=1.0004, steps=2)})
    results, database = run_parametric_sweep(config, wigley_catalog(), tmp_path)
    assert [r.draft for r in results] == pytest.approx([3, 3.0012])
    assert len(list((tmp_path / "meshes").glob("*.gdf"))) == 2
    assert len(list(database.query({}))) == 2


@pytest.mark.parametrize("values", [[.2, np.nan], []])
@pytest.mark.parametrize("destination", ["database", "peaks"])
def test_missing_sweep_samples(values, destination):
    from digitalmodel.hydrodynamics.parametric_hull_analysis.models import (
        SweepResultEntry, DepthClassification,
    )
    from digitalmodel.hydrodynamics.parametric_hull_analysis.sweep import _to_rao_db_entry

    amplitudes = np.zeros((len(values), 1, 6))
    amplitudes[:, 0, 2] = values
    result = SimpleNamespace(omegas=np.array([.5, 1][:len(values)]), headings=np.array([np.pi/2]),
                             rao_amplitude=amplitudes, rao_phase=np.zeros_like(amplitudes),
                             dof_names=["Surge", "Sway", "Heave", "Roll", "Pitch", "Yaw"])
    entry = SweepResultEntry("ship", {}, 100, 20, 5, .8, None, result, DepthClassification.DEEP)
    with pytest.raises(ValueError, match="finite|empty"):
        if destination == "database":
            _to_rao_db_entry(entry, result, SimpleNamespace(name="ship"))
        else:
            sweep_to_dataframe([entry])
