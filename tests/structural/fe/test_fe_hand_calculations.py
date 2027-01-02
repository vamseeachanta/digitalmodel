"""Hand-calculation checks of the structural ``fe`` workflows (#3324).

Comparator class: closed-form. Every expected value below is written out from
elementary beam theory (Euler-Bernoulli cantilever and Euler column), not read
from the code under test:

- cantilever, tip force P: tip deflection P L^3 / (3 E I), root moment P L;
- cantilever, tip moment M0: tip deflection M0 L^2 / (2 E I), moment M0 throughout;
- solid rectangle b x h: I = b h^3 / 12, A = b h, extreme fibre c = h / 2;
- Euler column, fixed-free (K = 2): Pcr = pi^2 E I / (2 L)^2.

Reference for the formulas: Timoshenko and Gere, Theory of Elastic Stability,
2nd ed. (1961), section 2.1 (Euler column), and any strength-of-materials text
for the cantilever deflections.
"""

import math

import pytest

from digitalmodel.structural.fe import elastic_buckling_workflow, von_mises_workflow

E = 2.0e11  # Pa, synthetic
B, H = 0.06, 0.10  # m, solid rectangle
I = B * H**3 / 12.0  # 5.0e-6 m^4
A = B * H  # 6.0e-3 m^2
C = H / 2.0  # 0.05 m
L = 2.0  # m
P = 1000.0  # N
SIGMA_Y = 355e6  # Pa
N_ELEMENTS = 4


def _beam(tmp_path, loads, *, bcs=None, n=N_ELEMENTS, nodes=None):
    nodes = nodes or [{"id": k, "x": L * k / n, "y": 0.0} for k in range(n + 1)]
    return {
        "basename": "hand",
        "_config_dir_path": str(tmp_path),
        "von_mises": {
            "nodes": nodes,
            "elements": [
                {"id": k, "node1": k, "node2": k + 1, "I": I, "A": A} for k in range(n)
            ],
            "boundary_conditions": bcs or {"fixed_nodes": [0]},
            "loads": loads,
            "material": {"E": E, "nu": 0.3, "sigma_y": SIGMA_Y},
        },
    }


def test_section_constants_are_the_hand_values():
    assert I == pytest.approx(5.0e-6, rel=1e-12)
    assert A == pytest.approx(6.0e-3, rel=1e-12)
    # The element's extreme fibre 0.5 sqrt(I / (A / 12)) equals h / 2 for a solid rectangle.
    assert 0.5 * math.sqrt(I / (A / 12.0)) == pytest.approx(C, rel=1e-12)


def test_cantilever_tip_force_matches_closed_form(tmp_path):
    summary = von_mises_workflow.router(
        _beam(tmp_path, [{"node": N_ELEMENTS, "direction": "y", "magnitude": -P}])
    )["von_mises"]
    # delta = 1000 * 8 / (3 * 2e11 * 5e-6) = 2.6667e-3 m
    assert summary["max_displacement"] == pytest.approx(2.0 / 750.0, rel=1e-9)
    # sigma = P L c / I = 1000 * 2 * 0.05 / 5e-6 = 20 MPa at the root
    assert summary["max_stress"] == pytest.approx(20.0e6, rel=1e-9)
    assert summary["min_safety_factor"] == pytest.approx(355.0 / 20.0, rel=1e-9)
    assert summary["n_critical"] == 0


def test_cantilever_tip_moment_matches_closed_form(tmp_path):
    m0 = 500.0  # N m
    summary = von_mises_workflow.router(
        _beam(tmp_path, [{"node": N_ELEMENTS, "direction": "moment", "magnitude": m0}])
    )["von_mises"]
    # Tip deflection M0 L^2 / (2 E I) = 500 * 4 / 2e6 = 1e-3 m; with L = 2 m the
    # tip rotation M0 L / (E I) = 1e-3 rad has the same magnitude. A moment
    # applied as a transverse force of 500 N would give 1.333e-3 m instead.
    assert summary["max_displacement"] == pytest.approx(1.0e-3, rel=1e-9)
    # Uniform moment: sigma = M0 c / I = 5 MPa in every element.
    assert summary["max_stress"] == pytest.approx(5.0e6, rel=1e-9)


def test_root_stress_does_not_depend_on_mesh(tmp_path):
    """Nodal loads give exact end moments, so refinement leaves the peak unchanged."""
    for n in (1, 2, 8):
        summary = von_mises_workflow.router(
            _beam(tmp_path, [{"node": n, "direction": "y", "magnitude": -P}], n=n)
        )["von_mises"]
        assert summary["max_stress"] == pytest.approx(20.0e6, rel=1e-9)


@pytest.mark.parametrize(
    "case, message",
    [
        ({"loads": [{"node": 4, "direction": "x", "magnitude": -P}]}, "load direction"),
        ({"bcs": {"pinned_nodes": [0]}}, "not read by this solver"),
        (
            {"nodes": [{"id": k, "x": 0.0, "y": L * k / 4} for k in range(5)]},
            "must run along \\+x",
        ),
        (
            {"nodes": [{"id": k, "x": -L * k / 4, "y": 0.0} for k in range(5)]},
            "must run along \\+x",
        ),
    ],
)
def test_von_mises_refuses_inputs_the_element_cannot_represent(tmp_path, case, message):
    loads = case.get("loads", [{"node": 4, "direction": "y", "magnitude": -P}])
    cfg = _beam(tmp_path, loads, bcs=case.get("bcs"), nodes=case.get("nodes"))
    with pytest.raises(ValueError, match=message):
        von_mises_workflow.router(cfg)


def test_fixed_free_column_matches_euler_with_k_2(tmp_path):
    n = 8
    cfg = {
        "basename": "hand",
        "_config_dir_path": str(tmp_path),
        "elastic_buckling": {
            "nodes": [{"id": k, "x": L * k / n, "y": 0.0} for k in range(n + 1)],
            "elements": [
                {"id": k, "node1": k, "node2": k + 1, "I": I, "A": A} for k in range(n)
            ],
            "boundary_conditions": {"fixed_nodes": [0]},
            "loads": [{"node": n, "direction": "x", "magnitude": -1.0}],
            "material": {"E": E, "nu": 0.3, "sigma_y": SIGMA_Y},
            "axial_force": 1.0,
            "num_modes": 2,
            "reference": {"effective_length_factor": 2.0, "euler_tolerance": 1e-3},
        },
    }
    summary = elastic_buckling_workflow.router(cfg)["elastic_buckling"]
    # Pcr = pi^2 * 2e11 * 5e-6 / 4^2 = 616,850.3 N
    assert summary["euler_reference_load"] == pytest.approx(
        math.pi**2 * 2.0e11 * 5.0e-6 / 16.0, rel=1e-12
    )
    assert summary["first_critical_load"] == pytest.approx(616850.275, rel=1e-4)


def _unit_beam(tmp_path, load=-1000):
    cfg = _beam(tmp_path, [dict(node=1, direction="y", magnitude=load)], n=1)
    cfg["von_mises"]["nodes"][1]["x"] = 1
    cfg["von_mises"]["material"]["sigma_y"] = 250e6
    return cfg


def test_circle_extreme_fibre(tmp_path):
    cfg = _unit_beam(tmp_path, -25500)
    inertia = math.pi*0.1**4/64
    cfg["von_mises"]["elements"][0].update(A=math.pi*0.1**2/4, I=inertia, c=0.05)
    result = von_mises_workflow.router(cfg)["von_mises"]
    assert result["max_stress"] == pytest.approx(25500*0.05/inertia)
    assert result["n_critical"] == 1


def test_translation_only(tmp_path):
    result = von_mises_workflow.router(_unit_beam(tmp_path))["von_mises"]
    assert result["max_displacement"] == pytest.approx(1000/(3*E*I))


@pytest.mark.parametrize("group,key,value", [
    ("elements", "A", -A), ("elements", "A", math.nan), ("elements", "I", -I),
    ("loads", "magnitude", math.nan), ("loads", "node", 0.9), ("loads", "node", False),
    ("elements", "node1", 0.1),
])
def test_unusable_beam_input(tmp_path, group, key, value):
    cfg = _unit_beam(tmp_path, -27000)
    cfg["von_mises"][group][0][key] = value
    with pytest.raises(ValueError):
        von_mises_workflow.router(cfg)


def _circle(tmp_path, c):
    cfg = _unit_beam(tmp_path, -55000)
    cfg["von_mises"]["elements"][0].update(A=math.pi*0.1**2/4, I=math.pi*0.1**4/64, c=c)
    return cfg


def test_extreme_fibre_below_radius_of_gyration(tmp_path):
    """Review round 2 point 3: c=0.020 m < sqrt(I/A)=0.025 m gave a false pass."""
    with pytest.raises(ValueError, match="sqrt"):
        von_mises_workflow.router(_circle(tmp_path, 0.020))


def test_extreme_fibre_at_radius_of_gyration(tmp_path):
    # Lower bound c = sqrt(I/A) = d/4 = 0.025 m: 55,000 * 0.025 / (pi 0.1^4/64) = 280.113 MPa.
    result = von_mises_workflow.router(_circle(tmp_path, 0.025))["von_mises"]
    assert result["max_stress"] == pytest.approx(280.113e6, rel=1e-5)
    assert result["n_critical"] == 1


@pytest.mark.parametrize("c", [0.0, -0.05, math.nan, math.inf, True, None, 1j])
def test_unusable_extreme_fibre(tmp_path, c):
    with pytest.raises((ValueError, TypeError)):
        von_mises_workflow.router(_circle(tmp_path, c))


def test_beam_element_domain():
    import numpy as np
    from digitalmodel.infrastructure.base_solvers.structural.elements.beam_element import (
        BeamElement,
    )
    def make(**kw):
        args = dict(elem_id=1, node1=1, node2=2, coord1=[0, 0], coord2=[1, 0],
                    E=np.int64(200_000_000_000), I=np.int32(2), A=np.int32(8))
        return BeamElement(**{**args, **kw})
    assert make(extreme_fibre_m=np.int32(1)).extreme_fibre_m == 1.0  # sqrt(2/8) = 0.5 <= 1
    for bad in [dict(A=True), dict(I=np.nan), dict(E=np.timedelta64(1, "s")),
                dict(coord2=[np.nan, 0]), dict(extreme_fibre_m=np.bool_(True)),
                dict(extreme_fibre_m=0.4)]:
        with pytest.raises((ValueError, TypeError)):
            make(**bad)
