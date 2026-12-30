"""CalculiX cross-check deck for the RC lateral buckling model (#5841)."""
import math
import shutil
import subprocess

import numpy as np
import pytest

from digitalmodel.subsea.pipeline.global_buckling import rc_calculix
from digitalmodel.subsea.pipeline.global_buckling.rc_calculix import (
    calculix_deck,
    last_displacements,
    screen_displacements,
)
from digitalmodel.subsea.pipeline.global_buckling.residual_curvature import (
    OperatingLoads,
    RCLayout,
    Seabed,
    SolverSettings,
    solve_rc_buckling,
)

EI = 207e9 * math.pi / 64 * (0.3239**4 - (0.3239 - 2 * 0.0143) ** 4)


def _card(deck, name):
    lines = deck.splitlines()
    return lines[lines.index(name) + 1:]


def test_deck_hand_values():
    deck = calculix_deck(layout=RCLayout(rc_length_m=40.0))
    assert _card(deck, "*ELASTIC")[0] == "2.070000000e+11,0."  # nu = 0 in the beam
    cload = _card(deck, "*CLOAD,AMPLITUDE=AM")[:4]
    assert [c.split(",")[:2] for c in cload] == [["960", "2"], ["962", "2"],
                                                ["1040", "2"], ["1042", "2"]]
    # EI / (R h): 34 569 624 N m2 / 150 m / 1 m = 230 464.16 N.
    assert float(cload[0].split(",")[2]) == pytest.approx(EI / 150.0, rel=1e-9)
    assert float(cload[1].split(",")[2]) == pytest.approx(-EI / 150.0, rel=1e-9)
    # Lay: -H/(EA alpha); EA = 207e9 * 0.0139087 m2 = 2.87910e9 N.
    ea = 207e9 * math.pi / 4 * (0.3239**2 - 0.2953**2)
    amp = [float(v) for v in _card(deck, "*AMPLITUDE,NAME=AT,TIME=TOTAL TIME")[0].split(",")]
    assert amp[3] == pytest.approx(-50e3 / ea / 1.17e-5, rel=1e-9)
    a_i = math.pi / 4 * 0.2953**2
    assert amp[5] - amp[3] == pytest.approx(15e6 * a_i * 0.4 / ea / 1.17e-5, rel=1e-9)
    assert amp[7] - amp[5] == pytest.approx(120.0, rel=1e-9)
    assert deck.count("*STEP") == 4 and deck.count("*DYNAMIC") == 4
    springs = _card(deck, "*ELEMENT,TYPE=SPRINGA,ELSET=SLAT")
    assert next(i for i, c in enumerate(springs) if c.startswith("*")) == 999
    assert calculix_deck(lay_only=True).count("*STEP") == 1


def test_finite_couple_midspan_response_is_mesh_dependent():
    # Simply supported elastic beam, L=40 m. Unit-load integration of the
    # exact moments gives 2 * integral(x/2, 10..20) / R = 1 m at midspan.
    layout = RCLayout(route_length_m=40, rc_length_m=20, rc_radius_m=150)
    deck = calculix_deck(layout=layout, element_length_m=10)
    displacement = 0.0
    for load in _card(deck, "*CLOAD,AMPLITUDE=AM")[:4]:
        node, _, force = load.split(",")
        x = (int(node) - 1) * 5
        a = min(x, 40 - x)
        # Euler-Bernoulli midspan influence ordinate for a point load.
        displacement += float(force) * a * (3 * 40**2 - 4 * a**2) / (48 * EI)
    assert abs(displacement) == pytest.approx(35 / 36)
    assert "mesh-dependent" in rc_calculix.__doc__


def test_rc_end_built_from_decimal_inputs_is_on_the_grid():
    length = 0.1 * 400  # 40.00000000000001
    assert calculix_deck(layout=RCLayout(rc_length_m=length)) == calculix_deck(
        layout=RCLayout(rc_length_m=40.0))
    calculix_deck(layout=RCLayout(route_length_m=0.5 * 2000, rc_spacing_m=1000.0),
                  element_length_m=0.5)
    two = sum([0.1] * 20)  # 1.9999999999999998: on the two-element limit
    assert calculix_deck(layout=RCLayout(rc_length_m=two)).count("*CLOAD") == 1


@pytest.mark.parametrize("kw", [
    dict(layout=RCLayout(route_length_m=40, rc_length_m=40)),
    dict(layout=RCLayout(end_condition="free")),
    dict(layout=RCLayout(rc_spacing_m=250.0)),
    dict(layout=RCLayout(rc_length_m=40.5)),
    dict(layout=RCLayout(rc_length_m=0.0)),
    dict(layout=RCLayout(rc_length_m=1.0)),
    dict(element_length_m=0.3),
    dict(seabed=Seabed(lateral_mobilisation_m=1e3)),
])
def test_unsupported_layouts_are_refused(kw):
    with pytest.raises(ValueError):
        calculix_deck(**kw)


@pytest.mark.parametrize("name", ["element_length_m", "period_s", "stabilisation"])
@pytest.mark.parametrize("bad", [math.nan, math.inf, 0.0, -1.0, True, np.bool_(True),
                                 None, "1", 1j])
def test_bad_scalars_are_refused(name, bad):
    with pytest.raises((TypeError, ValueError)):
        calculix_deck(**{name: bad})


def test_numpy_scalars_give_the_same_deck():
    assert calculix_deck(element_length_m=np.int32(1), period_s=np.float64(100.0)) == \
        calculix_deck()
    with pytest.raises(TypeError):
        calculix_deck(lay_only=1)


def test_last_block_is_read_and_bad_text_refused():
    head = " displacements (vx,vy,vz) for set NALL and time  {}\n\n"
    text = (head.format("0.5") + "  1  1.0  2.0  3.0\n" + head.format("1.0")
            + "  1  4.0  5.0  6.0\n  2  7.0  8.0  9.0\n")
    assert last_displacements(text).tolist() == [[4.0, 5.0, 6.0], [7.0, 8.0, 9.0]]
    with pytest.raises(ValueError):
        last_displacements("no block")
    with pytest.raises(ValueError):
        last_displacements(head.format("1.0") + "  1  nan  0.0  0.0\n")
    with pytest.raises(ValueError):
        last_displacements(head.format("1.0") + "  1  x  0.0  0.0\n")


@pytest.mark.parametrize("rows", [
    "", "1 0 0 0\n2 0 0.001\n3 0 0 0", "1 0 0 0\n3 0 0 0",
    "1 0 0 0\n1 0 0 0", "2 0 0 0", "1 0 0 0 0",
])
def test_incomplete_or_misnumbered_displacements(rows):
    with pytest.raises(ValueError, match="displacement"):
        last_displacements("displacements (vx,vy,vz) for set NALL and time 1\n" + rows)


def test_displacements_stop_at_next_set():
    header = " displacements (vx,vy,vz) for set {} and time 1\n\n"
    data = header.format("NALL") + "1 0 0.001 0\n" + header.format("GRD") + "2 0 0 0\n"
    assert last_displacements(data).tolist() == [[0, 0.001, 0]]


def test_screen_straight_pipe_hand_value():
    # Straight pipe at operation: |k0| r_o in the RC, axial strain outside.
    layout = RCLayout(route_length_m=100.0, rc_spacing_m=100.0, rc_length_m=10.0)
    loads = OperatingLoads(external_pressure_pa=1e6)
    u = np.zeros((201, 3))
    out = screen_displacements(u, layout=layout, loads=loads)
    ea = 207e9 * math.pi / 4 * (0.3239**2 - 0.2953**2)
    a_i = math.pi / 4 * 0.2953**2
    eps0 = 1.17e-5 * 120 + 15e6 * a_i * 0.4 / ea - 50e3 / ea
    n_wall = -ea * eps0 + 15e6 * a_i - 1e6 * math.pi / 4 * 0.3239**2
    strain = 0.3239 / 2 / 150 - n_wall / ea
    assert out["peak_index"] == pytest.approx(strain * 207e9 / 450e6, rel=1e-9)
    assert 45.0 < out["peak_x_m"] < 55.0 and out["max_lateral_m"] == 0.0
    for bad in (np.zeros((200, 3)), np.full((201, 3), np.nan), np.zeros(603)):
        with pytest.raises(ValueError):
            screen_displacements(bad, layout=layout, loads=loads)
    with pytest.raises(ValueError):
        screen_displacements(u, layout=RCLayout(route_length_m=100.0, rc_spacing_m=40.0,
                                                rc_length_m=10.0), loads=loads)
    assert screen_displacements(np.zeros((401, 3)), layout=RCLayout(
        route_length_m=100.0, rc_spacing_m=100.0, rc_length_m=2.0),
        element_length_m=0.5)["peak_index"] > 0


CCX = shutil.which("ccx")


@pytest.mark.skipif(CCX is None, reason="CalculiX (ccx) not installed")
def test_lay_state_matches_the_python_solver(tmp_path):
    seabed = Seabed(lateral_friction=1.0, axial_friction=0.6)
    loads = OperatingLoads(temperature_rise_K=0.0, internal_pressure_pa=0.0,
                           external_pressure_pa=1e6)
    (tmp_path / "rc.inp").write_text(calculix_deck(seabed=seabed, loads=loads, lay_only=True))
    subprocess.run([CCX, "-i", "rc"], cwd=tmp_path, check=True, capture_output=True,
                   env={"OMP_NUM_THREADS": "4", "PATH": "/usr/bin:/bin"}, timeout=300)
    v_ccx = last_displacements((tmp_path / "rc.dat").read_text())[0::2, 1]
    py = solve_rc_buckling(seabed=seabed, loads=loads,
                           settings=SolverSettings(material="elastic"))
    for i in (0, 460, 470, 480, 490, 500, 1000):
        assert v_ccx[i] == pytest.approx(py.lateral_m[i], rel=2e-3, abs=1e-6)


@pytest.mark.parametrize("name", ["pipe", "seabed", "layout", "loads"])
@pytest.mark.parametrize("bad", [False, True, {}, ""])
def test_deck_defaults_require_none(name, bad):
    with pytest.raises(ValueError, match=name):
        calculix_deck(**{name: bad})


@pytest.mark.parametrize("name", ["pipe", "layout", "loads"])
@pytest.mark.parametrize("bad", [False, True])
def test_screen_defaults_require_none(name, bad):
    with pytest.raises(ValueError, match=name):
        screen_displacements(np.zeros((2001, 3)), **{name: bad})


@pytest.mark.parametrize("count", [1, 2])
def test_collapsed_segments_have_no_direction(count):
    u = np.zeros((2001, 3))
    # x = i h/2 + u_x = 0 for the first count + 1 nodes at h = 1 m.
    u[1:count + 1, 0] = -0.5 * np.arange(1, count + 1)
    with pytest.raises(ValueError, match="segment"):
        screen_displacements(u)
