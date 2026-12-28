"""Beam and shell checks using SI beam inputs and N, mm shell inputs."""
import math

import numpy as np
import pytest

from digitalmodel.structural.fe.deck_patch import DeckPatch, build_mesh, write_apdl
from digitalmodel.structural.fe.deck_patch_results import pedestal_far_field
from digitalmodel.structural.fe.elastic_buckling_workflow import router
from digitalmodel.structural.fe.model_builder import build_beam_model
from digitalmodel.structural.fe.panel_buckling import (
    PanelBucklingCriterion, PanelDefinition, assess_panel_buckling,
)
from digitalmodel.structural.structural_analysis.models import STEEL_GRADE_A
from digitalmodel.structural.structural_analysis.panel_buckling import (
    StiffenedPanelGeometry, StiffenerGeometry,
)


@pytest.fixture
def beam(tmp_path):
    return dict(nodes=[dict(id=i, x=i/2, y=0) for i in range(5)],
                elements=[dict(id=i, node1=i, node2=i+1, A=.006, I=5e-6) for i in range(4)],
                material=dict(E=2e11, nu=.3, sigma_y=355e6),
                boundary_conditions={"fixed_nodes": [0]},
                loads=[dict(node=4, direction="y", magnitude=20000)],
                axial_force=1000, num_modes=2, output_dir=str(tmp_path))


@pytest.mark.parametrize("field,value", [("A", -.006), ("I", 0), ("E", np.inf), ("magnitude", np.nan)])
def test_beam_inputs(beam, field, value):
    model = build_beam_model(beam, "beam")
    root = model.elements[0]
    # M c/I for a 2 m cantilever and c = 50 mm
    assert model.loads[0]["magnitude"] * 2 * .05 / root.I == pytest.approx(400e6)
    beam["loads" if field == "magnitude" else "elements"][0][field] = value
    with pytest.raises(ValueError, match=field):
        build_beam_model(beam, "beam")


@pytest.mark.parametrize("key", ["nodes", "elements"])
def test_duplicate_id(beam, key):
    beam[key].append(beam[key][0].copy())
    with pytest.raises(ValueError, match="duplicate"):
        build_beam_model(beam, "beam")


@pytest.mark.parametrize("key", ["length", "effective_length_factor", "euler_tolerance"])
def test_euler(beam, key):
    beam["reference"] = {key: math.nan}
    with pytest.raises(ValueError, match="finite"):
        router({"elastic_buckling": beam})
    # Cantilever K = 2. With K = 1 the reference is four times as large.
    beam["reference"] = {"length": 2, "euler_tolerance": .01}
    with pytest.raises(ValueError, match="first critical load"):
        router({"elastic_buckling": beam})


def test_criterion():
    geometry = StiffenedPanelGeometry(3000, 12, StiffenerGeometry(180, 9, 80, 12, 720))
    panels = {"P": PanelDefinition(geometry, STEEL_GRADE_A, stress_ratio=.5, q_factor=1)}
    stress = [dict(panel="P", sigma_x=-50, sigma_y=0, tau=5, unit="MPa")]
    with pytest.raises(ValueError, match="unsupported"):
        assess_panel_buckling(stress, panels, [PanelBucklingCriterion("P", "DNV-RP-C201", "7", "2010")])


def deck(fz, mz):
    return DeckPatch(length=1000, bay_spacing=500, n_bays=2, plate_t=10, web_h=200,
                     web_t=8, e_mpa=210000, nu=.3, footprint=(250, 750, 250, 750),
                     load_n=1, supports={"x0": (1, 2, 3), "x1": (2, 3)},
                     pedestal=(500, 250, 100, 600, 8), pedestal_load=(0, 0, fz, 0, 0, mz))


def test_apdl_forces():
    patch = deck(-10000, 0)
    mesh = build_mesh(patch, 4)
    # NumPy 2 includes the scalar type in repr, unlike the pinned NumPy 1.
    class TypedForce(np.float64):
        def __repr__(self):
            return f"np.float64({float(self)})"

    for node, vector in mesh.nodal_f.items():
        mesh.nodal_f[node] = tuple(map(TypedForce, vector))
    lines = write_apdl(patch, mesh).splitlines()
    loads = [float(line.split(",")[-1]) for line in lines if line.startswith("F,")]
    assert sum(loads) == pytest.approx(-10001)
    assert any(value == pytest.approx(-10000 / 24) for value in loads)


@pytest.mark.parametrize("mz", [0, 1e6])
def test_zero_reference(mz):
    xyz = [(500+r*np.cos(a), 250+r*np.sin(a), 300)
           for r in (96, 104) for a in np.arange(12)*np.pi/6]
    out = pedestal_far_field(deck(0, mz), xyz, np.zeros((24, 6)), 300)
    assert out["beam_peak_mpa"] == 0
    for key in ("peak_rel_diff", "node_peak_rel_diff", "max_node_dev_rel",
                "node_dev_harmonics_rel", "node_dev_residual_rel"):
        assert out[key] is None


def test_native_eigen_solve_matches_euler(beam):
    # Closing round, open point 2: SciPy's generalized eigen solve, not a stub.
    # Euler, cantilever K = 2: pi^2 * 2e11 * 5e-6 / (2 * 2)^2 = 616,850.275 N.
    import scipy.linalg

    from digitalmodel.infrastructure.base_solvers.structural.buckling import elastic_buckling
    assert elastic_buckling.eig is scipy.linalg.eig
    euler = math.pi**2 * 2e11 * 5e-6 / (2 * 2) ** 2
    assert euler == pytest.approx(616850.275, abs=1e-3)
    beam["reference"] = {"length": 2, "effective_length_factor": 2, "euler_tolerance": .001}
    result = router({"elastic_buckling": beam})["elastic_buckling"]
    assert result["euler_reference_load"] == pytest.approx(euler, rel=1e-12)
    # Four cubic beam elements: 616,870.487 N, 3.3e-5 above Euler.
    assert result["first_critical_load"] == pytest.approx(616870.487, rel=1e-6)
    assert result["euler_relative_error"] == pytest.approx(3.2766e-5, rel=1e-3)
    # Default K = 1: Euler 2,467,401.100 N, so the error is (2,467,401 - 616,870) / 2,467,401 = 0.75.
    beam["reference"] = {"length": 2, "euler_tolerance": .7499}
    with pytest.raises(ValueError, match="first critical load"):
        router({"elastic_buckling": beam})
    beam["reference"]["euler_tolerance"] = .7501
    assert router({"elastic_buckling": beam})["elastic_buckling"]["euler_relative_error"] == pytest.approx(
        1 - 616870.487 / 2467401.100, rel=1e-6)
