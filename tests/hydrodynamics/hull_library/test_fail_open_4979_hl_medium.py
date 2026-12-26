"""MEDIUM findings HL-12 to HL-19 and HL-22 of the fail-open audit #4979.

Each test reproduces the probe of the finding it is named after.
"""

from __future__ import annotations

import math

import numpy as np
import pytest
from pydantic import ValidationError

from digitalmodel.hydrodynamics.hull_library import decimation, lookup
from digitalmodel.hydrodynamics.hull_library.catalog import HullCatalog
from digitalmodel.hydrodynamics.hull_library.curvature_screen import CurvatureSignature
from digitalmodel.hydrodynamics.hull_library.mesh_generator import (
    HullMeshGenerator,
    MeshGeneratorConfig,
)
from digitalmodel.hydrodynamics.hull_library.mesh_refiner import (
    convergence_summary,
    generate_mesh_family,
)
from digitalmodel.hydrodynamics.hull_library.parametric_hull import (
    HullParametricSpace,
    ParametricRange,
)
from digitalmodel.hydrodynamics.hull_library.profile_schema import (
    HullProfile,
    HullStation,
    HullType,
)
from digitalmodel.hydrodynamics.hull_library.rao_database import (
    RAODatabase,
    RAODatabaseEntry,
)
from digitalmodel.hydrodynamics.hull_library.rao_registry import RaoRegistry
from digitalmodel.hydrodynamics.models import RAOData

NAN = math.nan
INF = math.inf


def _profile(top_z=10.0, **changes):
    """100 m x 10 m x 5 m box with offsets from the keel to ``top_z``."""
    values = dict(
        name="box", hull_type=HullType.BARGE, length_bp=100.0, beam=10.0, draft=5.0,
        depth=10.0, source="synthetic",
        stations=[
            HullStation(x_position=x, waterline_offsets=[(0.0, 5.0), (top_z, 5.0)])
            for x in (0.0, 50.0, 100.0)
        ],
    )
    return HullProfile(**{**values, **changes})


# -- HL-12, HL-22: profile ----------------------------------------------------------


@pytest.mark.parametrize(
    "changes",
    [
        {"length_bp": INF}, {"beam": NAN}, {"draft": 50.0}, {"displacement": -1000.0},
        {"displacement": NAN}, {"block_coefficient": NAN}, {"keel_profile": [(0.0, NAN)]},
    ],
)
def test_hl12_profile_refuses(changes):
    assert _profile(displacement=5125.0).displacement == 5125.0
    with pytest.raises(ValidationError):
        _profile(**changes)


@pytest.mark.parametrize("x, offsets", [(NAN, [(0, 1)]), (0, [(NAN, 1)]), (0, [(0, NAN)])])
def test_hl12_station_refuses_nan(x, offsets):
    with pytest.raises(ValidationError):
        HullStation(x_position=x, waterline_offsets=offsets)


def test_hl22_offsets_must_reach_the_draft():
    """Offsets to z = 3 m with a 5 m draft gave 2 m of invented hull side."""
    with pytest.raises(ValidationError, match="above the highest offset"):
        _profile(top_z=3.0)
    assert _profile(top_z=5.0).draft == 5.0


# -- HL-13, HL-14: RAO storage ------------------------------------------------------


def _database():
    rao = RAOData(
        frequencies=np.array([0.5, 1.0]), directions=np.array([0.0]),
        amplitudes=np.ones((2, 1, 6)), phases=np.zeros((2, 1, 6)), vessel_name="v",
    )
    db = RAODatabase()
    for name, scale in (("a", NAN), ("b", 5.0)):
        db.store(RAODatabaseEntry(name, {"length_scale": scale}, rao, {}))
    return db


def test_hl13_undefined_parameter_is_in_no_range():
    db = _database()
    assert list(db.query({"length_scale": (1, 2)})) == []
    assert [e.variation_id for e in db.query({"length_scale": (4, INF)})] == ["b"]


@pytest.mark.parametrize("bounds", [(NAN, NAN), (1.0, NAN), (2.0, 1.0)])
def test_hl13_bad_bounds_are_refused(bounds):
    with pytest.raises(ValueError, match="min <= max"):
        list(_database().query({"length_scale": bounds}))


def _register(registry, **changes):
    values = dict(
        hull_id="H", solver="orcawave", draft_m=10.0, headings_deg=[0.0],
        frequencies=np.array([0.5, 1.0]), amplitudes=np.ones((2, 1, 6)),
        phases=np.zeros((2, 1, 6)),
    )
    return registry.register_rao(**{**values, **changes})


def test_hl14_draft_filter(tmp_path):
    registry = RaoRegistry(tmp_path / "a" / "b" / "raos")
    _register(registry)
    _register(registry, draft_m=20.0)
    assert [r.draft_m for r in registry.get_raos("H", draft_m=10.2)] == [10.0]
    with pytest.raises(ValueError, match="draft_m must be finite"):
        registry.get_raos("H", draft_m=NAN)


@pytest.mark.parametrize(
    "changes, name",
    [
        ({"draft_m": -5.0}, "draft_m"),
        ({"frequencies": np.array([-0.5, 1.0])}, "frequencies"),
        ({"headings_deg": [0.0, 90.0]}, "amplitudes must have shape"),
        ({"amplitudes": -np.ones((2, 1, 6))}, "amplitudes must be >= 0"),
        ({"phases": np.zeros(7)}, "phases must have shape"),
        ({"phases": np.full((2, 1, 6), NAN)}, "phases must be finite"),
    ],
)
def test_hl14_unphysical_payload_is_refused(tmp_path, changes, name):
    registry = RaoRegistry(tmp_path / "a" / "b" / "raos")
    with pytest.raises(ValueError, match=name):
        _register(registry, **changes)
    assert registry.list_hulls() == []


# -- HL-15: curvature screen --------------------------------------------------------


def _signature(**changes):
    values = dict(
        I_D=1.0, I_D_plus=0.5, I_D_minus=0.5, a_flat=0.1, a_single=0.1, a_elliptic=0.5,
        a_saddle=0.3, lref=1.0, lref_mode="explicit_user", reliability="good",
        status="valid", valid_area_fraction=0.95, panel_count=1, vertex_count=1,
        hullprod_version="1", hull_type="tanker",
    )
    return CurvatureSignature(**{**values, **changes})


def test_hl15_clean_screen_needs_a_usable_signature():
    assert _signature().saddle_warning() is None
    assert _signature(status="mesh_representation_sensitive").saddle_warning() is None
    for changes, text in (
        ({"status": "invalid"}, "status"),
        ({"status": "quadrature_unconverged"}, "status"),
        ({"reliability": "poor"}, "reliability"),
        ({"valid_area_fraction": 0.02}, "valid area"),
        ({"valid_area_fraction": NAN}, "valid area"),
        ({"I_D": NAN}, "not finite"),
    ):
        warning = _signature(**changes).saddle_warning()
        assert "not evaluated" in warning and text in warning


# -- HL-16: parametric space --------------------------------------------------------


@pytest.mark.parametrize("field", ["ranges", "fixed_params"])
def test_hl16_unknown_scale_key_is_refused(field):
    catalog = HullCatalog()
    catalog.register_hull(_profile())
    value = ParametricRange(min=0.5, max=2.0, steps=2) if field == "ranges" else 2.0
    space = HullParametricSpace(base_hull_id="box", **{field: {"beam_scal": value}})
    with pytest.raises(ValueError, match="beam_scal"):
        list(space.generate_profiles(catalog))
    good = HullParametricSpace(base_hull_id="box", **{field: {"beam_scale": value}})
    assert [p.beam for _, p in good.generate_profiles(catalog)][-1] == 20.0


@pytest.mark.parametrize("lo, hi", [(NAN, NAN), (0.0, INF)])
def test_hl16_range_bounds_are_finite(lo, hi):
    with pytest.raises(ValidationError):
        ParametricRange(min=lo, max=hi, steps=2)


# -- HL-17: lookup ------------------------------------------------------------------


def _lngc(displacement_t):
    return lookup.get_hull_form(
        {"loa_m": 250, "beam_m": 43, "draft_m": 11.5, "displacement_t": displacement_t}
    )


def test_hl17_displacement_is_compared():
    """LNGC-250 at assumed Cb 0.75: 0.75 x 1.025 x 250 x 43 x 11.5 = 95 036.72 t (#6747)."""
    assert _lngc(95036.71875).displacement_ratio == pytest.approx(1.0, rel=1e-12)
    assert _lngc(1.0).displacement_ratio == pytest.approx(1 / 95036.71875)
    assert _lngc(None).displacement_ratio is None


def test_hl17_displacement_above_the_box_is_refused():
    """250 x 43 x 11.5 x 1.025 = 126 716 t."""
    assert _lngc(126_000.0).hull_id == "LNGC-250"
    with pytest.raises(ValueError, match="exceeds the 126716 t"):
        _lngc(5.0e6)


def test_hl17_distant_target_has_no_match():
    with pytest.raises(ValueError, match="no similar hull"):
        lookup.closest_hull(5000, 900, 300)


# -- HL-18, HL-19: mesh density -----------------------------------------------------


@pytest.fixture(scope="module")
def mesh():
    return HullMeshGenerator().generate(_profile(), MeshGeneratorConfig(target_panels=100))


@pytest.mark.parametrize("target", [0, -5, NAN])
def test_hl18_target_must_be_positive(mesh, target):
    with pytest.raises(ValueError, match="target_panels"):
        decimation.decimate_mesh(mesh, target)


def test_hl18_collapse_raises(mesh, monkeypatch):
    monkeypatch.setattr(
        decimation, "filter_degenerate_panels", lambda panels, verts: (panels[:0], verts)
    )
    with pytest.raises(RuntimeError, match="left no valid panel"):
        decimation.decimate_mesh(mesh, mesh.n_panels // 2)


def test_hl19_family_reports_the_ratio_as_built(mesh):
    original, refined = generate_mesh_family(mesh, factors=[1.0, 2.0])
    assert refined.metrics.panel_count == 4 * original.metrics.panel_count
    assert (refined.factor, refined.panel_ratio) == (2.0, 4.0)
    assert refined.mesh.metadata["density_factor"] == 4.0
    assert "| fine | 2.00 | 4.00 |" in convergence_summary([original, refined])


@pytest.mark.parametrize("factor", [0.0, -1.0, NAN, INF])
def test_hl19_bad_factor_is_refused(mesh, factor):
    with pytest.raises(ValueError, match="factors must be finite"):
        generate_mesh_family(mesh, factors=[factor])
