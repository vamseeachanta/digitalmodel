"""Run the parametric hull sweep end to end with Capytaine on two small hulls.

The path under test is: parameter space, mesh, GDF file, BEM solve, response
amplitudes and database. Hulls are Wigley forms of 50 m and 75 m with a coarse
mesh, so the checks are physical limits, not a validation of accuracy.
"""
import numpy as np
import pytest

pytest.importorskip("capytaine")

from digitalmodel.hydrodynamics.hull_library import HullCatalog, RAODatabase
from digitalmodel.hydrodynamics.hull_library.parametric_form import (
    MonohullFormParameters,
    generate_profile,
)
from digitalmodel.hydrodynamics.hull_library.parametric_hull import ParametricRange
from digitalmodel.hydrodynamics.parametric_hull_analysis.models import (
    DepthClassification,
    SweepConfig,
)
from digitalmodel.hydrodynamics.parametric_hull_analysis.sweep import run_parametric_sweep

HEAVE, PITCH = 2, 4
GRAVITY = 9.81


@pytest.fixture(scope="module")
def sweep(tmp_path_factory):
    output = tmp_path_factory.mktemp("sweep")
    catalog = HullCatalog()
    catalog.register_hull(generate_profile(MonohullFormParameters(
        length_bp=50.0, beam=7.5, draft=3.0, depth=5.0, cb=4 / 9, wigley=True,
        parallel_midbody_fraction=0, bilge_radius_fraction=0), name="wigley"))
    config = SweepConfig(
        base_hull_id="wigley", ranges={"length_scale": ParametricRange(min=1.0, max=1.5, steps=2)},
        t_min=4, t_max=25, n_periods=6, headings_deg=[180.0], water_depth=200.0,
        target_panels=300)
    results, database = run_parametric_sweep(config, catalog, output)
    return results, database, output


def amplitude(result, dof):
    """Head-sea amplitudes ordered from the shortest to the longest period."""
    order = np.argsort(result.rao_result.omegas)[::-1]
    return np.asarray(result.rao_result.rao_amplitude)[order, 0, dof]


def test_every_hull_gives_finite_responses(sweep):
    results, _, _ = sweep
    assert [r.length_bp for r in results] == [50.0, 75.0]
    assert [r.hull_params for r in results] == [{"length_scale": 1.0}, {"length_scale": 1.5}]
    for result in results:
        values = np.asarray(result.rao_result.rao_amplitude)
        assert values.shape == (6, 1, 6)
        assert np.isfinite(values).all() and (values >= 0).all()
        assert result.depth_class is DepthClassification.DEEP


def test_long_waves_carry_the_hull(sweep):
    """At 25 s the hull follows the surface: heave near 1 and pitch near k."""
    results, _, _ = sweep
    omega = 2 * np.pi / 25.0
    for result in results:
        assert min(result.rao_result.omegas) == pytest.approx(omega)
        assert amplitude(result, HEAVE)[-1] == pytest.approx(1.0, abs=0.02)
        assert amplitude(result, PITCH)[-1] == pytest.approx(omega**2 / GRAVITY, rel=0.15)


def test_longer_hull_moves_less_in_short_waves(sweep):
    short, long = (amplitude(result, HEAVE) for result in sweep[0])
    assert (long[:3] < short[:3]).all()
    assert short[0] < 0.2


def test_saved_database_returns_the_same_responses(sweep):
    results, _, output = sweep
    assert (output / "meshes/wigley__length_scale=1.5.gdf").is_file()
    database = RAODatabase()
    database.load_from_disk(output / "rao_database.parquet")
    for result in results:
        entry = database.get_by_id(result.variation_id)
        assert entry.hull_params == result.hull_params
        np.testing.assert_allclose(entry.rao_data.amplitudes, result.rao_result.rao_amplitude)
        np.testing.assert_allclose(entry.rao_data.directions, [180.0])
