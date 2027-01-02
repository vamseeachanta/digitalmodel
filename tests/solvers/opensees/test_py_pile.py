"""OpenSees p-y pile chain (#4180): checks run without openseespy; solves skip without it."""

import math

import numpy as np
import pytest

from digitalmodel.geotechnical.py_curves import ClayLayer, Curve, SoftClay, assemble_py_family, solve_lateral_pile
from digitalmodel.solvers.opensees import is_opensees_available, solve_lateral_pile as linear_pile, solve_py_pile

needs_opensees = pytest.mark.skipif(not is_opensees_available(), reason="openseespy cannot be imported or loaded")

# Assumed arithmetic example (not a published case): 24 m, D = 1 m pile in
# Matlock soft clay su 20 kPa, gamma' 6 kN/m3, eps50 0.02, J 0.5; EI 1.5e6 kN m2.
L, N, EI, H = 24.0, 240, 1.5e6, 100.0
Z = np.linspace(0.0, L, N + 1)
GRID = [0.0] + np.geomspace(1e-4, 0.5, 40).tolist()
CLAY = assemble_py_family(layers=(ClayLayer(0, 24, SoftClay(20, 6, 0.02, 0.5)),), depths_m=Z,
                          diameter_m=1, displacements_m=GRID).curves
LINEAR = (Curve((0.0, 1.0), (0.0, 1.0e4), "kN/m", True),) * 201  # k = 1e4 kN/m2
BAD = [float("nan"), float("inf"), None, True, np.bool_(True), 1 + 0j, "1",
       np.timedelta64(1, "s"), np.datetime64("2026-01-01"), np.ma.masked]


@needs_opensees
def test_matches_independent_finite_difference_solver():
    """py_curves.solve_lateral_pile (central differences) is the independent reference."""
    ref = solve_lateral_pile(depths_m=Z, ei_kn_m2=EI, curves=CLAY, head_shear_kn=H,
                             displacement_tolerance_m=1e-10, force_tolerance_kn=1e-7,
                             max_iterations=5000, relaxation=0.5)
    out = solve_py_pile(L, EI, CLAY, head_shear=H)
    y_ref = np.array(ref.displacements_m)
    assert out["deflection"][0] == pytest.approx(y_ref[0], rel=1e-3)
    assert np.max(np.abs(out["deflection"] - y_ref)) < 1e-3 * y_ref[0]
    m_ref = EI * np.diff(y_ref, 2) / (L / N) ** 2  # curvature of the reference line
    assert np.max(np.abs(out["moment"])) == pytest.approx(np.max(np.abs(m_ref)), rel=1e-2)
    assert out["reaction"] == pytest.approx(np.array(ref.soil_reaction_kn_m), rel=1e-2, abs=0.05)


@needs_opensees
@pytest.mark.parametrize("shear, moment", [(100.0, 0.0), (0.0, 100.0), (-50.0, 80.0)])
def test_linear_backbone_matches_linear_chain(shear, moment):
    """Same model, same signs: a linear backbone gives the linear chain's result."""
    lin = linear_pile(20.0, 1.0e5, 1.0e4, n_elements=200, head_shear=shear, head_moment=moment)
    out = solve_py_pile(np.int32(20), np.int32(100000), LINEAR, head_shear=shear,
                        head_moment=moment, n_steps=np.int32(1))
    for key in ("deflection", "rotation"):
        assert out[key] == pytest.approx(lin[key], rel=1e-9, abs=1e-12 * np.max(np.abs(lin[key])))
    assert out["moment"] == pytest.approx(lin["moment"], abs=1e-8 * np.max(np.abs(lin["moment"])))
    assert out["moment"][0] == moment


@needs_opensees
def test_load_beyond_capacity_is_refused():
    plateau = (Curve((0.0, 0.01), (0.0, 10.0), "kN/m", True),) * 41  # 10 kN/m over 4 m: 40 kN
    with pytest.raises(RuntimeError):
        solve_py_pile(4.0, 1.0e5, plateau, head_shear=60.0)


def test_zero_load_returns_zero_without_a_solve():
    out = solve_py_pile(L, EI, CLAY)
    assert not np.any(out["deflection"]) and not np.any(out["moment"])


@pytest.mark.parametrize("bad", BAD + [0.0, -1.0])
@pytest.mark.parametrize("name", ["length", "EI"])
def test_positive_inputs_refuse_bad_values(name, bad):
    args = {"length": L, "EI": EI, "curves": CLAY, "head_shear": H}
    args[name] = bad
    with pytest.raises((TypeError, ValueError)):
        solve_py_pile(**args)


@pytest.mark.parametrize("bad", BAD)
@pytest.mark.parametrize("name", ["head_shear", "head_moment"])
def test_loads_refuse_bad_values(name, bad):
    with pytest.raises((TypeError, ValueError)):
        solve_py_pile(L, EI, CLAY, **{name: bad})


@pytest.mark.parametrize("bad", BAD + [0, 1001, 4.0, np.float64(4.0)])
def test_n_steps_refuses_bad_values(bad):
    with pytest.raises((TypeError, ValueError)):
        solve_py_pile(L, EI, CLAY, head_shear=H, n_steps=bad)


@pytest.mark.parametrize("steps", [1, 1000, np.int64(1000)])
def test_n_steps_limits_pass_the_checks(steps):
    """Both ends of [1, 1000] get past the checks (zero load: no solve)."""
    assert solve_py_pile(L, EI, CLAY, n_steps=steps)["deflection"].shape == (N + 1,)


@pytest.mark.parametrize("curves, error", [
    ("abc", TypeError), (5, TypeError), (None, TypeError), ([1.0] * 5, TypeError),
    (CLAY[:2], ValueError),  # one element
    ((Curve((0, 1), (0, 1), "kPa", True),) * 5, ValueError),
    ((Curve((0, 1), (0, 1), "kN/m", False),) * 5, ValueError),
    ((Curve((0, 1), (0, 0), "kN/m", True),) * 5, ValueError),  # no support at all
    ((Curve((0, 1), (0, 1), "kN/m", True),) + (Curve((0, 1), (0, 0), "kN/m", True),) * 4, ValueError),
])
def test_curves_refuse_malformed_input(curves, error):
    with pytest.raises(error):
        solve_py_pile(L, EI, curves, head_shear=H)


def test_element_count_limits():
    """3 curves (2 elements) and 2001 curves (2000) pass; 2002 curves are refused."""
    spring = Curve((0, 1), (0, 1.0e4), "kN/m", True)
    assert solve_py_pile(1.0, 1.0, (spring,) * 3)["z"].shape == (3,)
    assert solve_py_pile(2000.0, 1.0, (spring,) * 2001)["z"].shape == (2001,)
    with pytest.raises(ValueError):
        solve_py_pile(2001.0, 1.0, (spring,) * 2002)
    assert math.isclose(solve_py_pile(0.3, 1.0, (spring,) * 4)["z"][1], 0.1, rel_tol=1e-9)


@needs_opensees
def test_springs_past_the_last_point_hold_a_constant_tail():
    """Top springs saturate at 10 kN/m beyond 1 mm; the reactions still balance 50 kN."""
    weak = Curve((0.0, 0.001), (0.0, 10.0), "kN/m", True)
    stiff = Curve((0.0, 1.0), (0.0, 1.0e4), "kN/m", True)
    out = solve_py_pile(10.0, 1.0e4, (weak,) * 6 + (stiff,) * 45, head_shear=50.0)
    assert out["deflection"][:6].min() > 0.001
    assert out["reaction"][:6] == pytest.approx([10.0] * 6, rel=1e-12)
    tributary = np.full(51, 0.2)
    tributary[[0, -1]] = 0.1
    assert np.sum(out["reaction"] * tributary) == pytest.approx(50.0, rel=1e-9)


@needs_opensees
def test_solve_keeps_the_callers_opensees_model():
    """The second reader's repro: a model the caller has open survives a solve."""
    import openseespy.opensees as ops

    ops.wipe()
    ops.model("basic", "-ndm", 2, "-ndf", 3)
    ops.node(901, 0.0, 0.0)
    try:
        spring = Curve((0, 1), (0, 10000), "kN/m", True)
        out = solve_py_pile(2, 100000, [spring] * 3, head_shear=1)
        assert out["deflection"][0] > 0.0
        assert 901 in ops.getNodeTags()
        with pytest.raises(RuntimeError):  # a failed solve keeps it too
            solve_py_pile(4.0, 1.0e5, (Curve((0.0, 0.01), (0.0, 10.0), "kN/m", True),) * 41,
                          head_shear=60.0)
        assert ops.getNodeTags() == [901]
    finally:
        ops.wipe()


def test_solve_never_touches_the_callers_opensees_module(monkeypatch, tmp_path):
    """A native library load failure in the worker leaves the caller's module alone."""
    import sys
    import types

    calls = []
    fake = types.ModuleType("openseespy.opensees")
    fake.__getattr__ = lambda name: (lambda *a, **k: calls.append(name))
    package = types.ModuleType("openseespy")
    package.opensees = fake
    monkeypatch.setitem(sys.modules, "openseespy", package)
    monkeypatch.setitem(sys.modules, "openseespy.opensees", fake)
    # The worker starts a fresh interpreter. Reproduce OpenSeesPy's RuntimeError
    # on import regardless of which native libraries are installed.
    (tmp_path / "openseespy.py").write_text('raise RuntimeError("native library unavailable")\n')
    monkeypatch.setenv("PYTHONPATH", str(tmp_path))
    spring = Curve((0, 1), (0, 10000), "kN/m", True)
    with pytest.raises(RuntimeError, match="native library unavailable"):
        solve_py_pile(2, 100000, [spring] * 3, head_shear=1)
    assert calls == []


def test_a_hung_worker_is_killed_and_reported(monkeypatch, tmp_path):
    """The second reader's point 1 (round 3): the worker launch has a timeout."""
    import time

    from digitalmodel.solvers.opensees import py_pile

    hang = tmp_path / "hang.py"
    hang.write_text("import time\ntime.sleep(60)\n")
    monkeypatch.setattr(py_pile, "_WORKER", hang)
    start = time.monotonic()
    with pytest.raises(RuntimeError, match="timed out after 0.5 s"):
        py_pile._run_worker({}, timeout=0.5)
    assert time.monotonic() - start < 30.0


def test_the_default_worker_timeout_is_600_s():
    import inspect

    from digitalmodel.solvers.opensees import py_pile

    assert py_pile.WORKER_TIMEOUT_S == 600.0
    assert inspect.signature(py_pile._run_worker).parameters["timeout"].default == 600.0


@pytest.mark.parametrize("bad", BAD + [0.0, -1.0])
def test_worker_timeout_refuses_bad_values(bad):
    from digitalmodel.solvers.opensees import py_pile

    with pytest.raises((TypeError, ValueError)):
        py_pile._run_worker({}, timeout=bad)


@pytest.mark.parametrize("rotation", [[0.0, 0.0], [], [0.0] * 4, [[0.0, 0.0, 0.0]]])
def test_a_worker_reply_of_the_wrong_length_is_refused(monkeypatch, rotation):
    """The second reader's s3 point 2: rotation must hold n + 1 values.

    The stand-in deflection balances H = 1 kN: 1e4 x (0.5 x 2e-4) = 1 kN, torque 0.
    """
    from digitalmodel.solvers.opensees import py_pile

    monkeypatch.setattr(py_pile, "_run_worker", lambda job, timeout=600.0: {
        "deflection": [2e-4, 0.0, 0.0], "rotation": rotation})
    spring = Curve((0, 1), (0, 10000), "kN/m", True)
    with pytest.raises(RuntimeError, match="values"):
        solve_py_pile(2, 100000, [spring] * 3, head_shear=1)


@pytest.mark.parametrize("deflection", [[1e-4, 0.0], [], [1e-4, 5e-5, 0.0, 0.0]])
def test_a_worker_deflection_of_the_wrong_length_is_refused(monkeypatch, deflection):
    from digitalmodel.solvers.opensees import py_pile

    monkeypatch.setattr(py_pile, "_run_worker", lambda job, timeout=600.0: {
        "deflection": deflection, "rotation": [0.0, 0.0, 0.0]})
    spring = Curve((0, 1), (0, 10000), "kN/m", True)
    with pytest.raises(RuntimeError, match="values"):
        solve_py_pile(2, 100000, [spring] * 3, head_shear=1)
