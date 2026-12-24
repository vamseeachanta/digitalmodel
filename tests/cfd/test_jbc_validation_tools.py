"""Checks of the JBC validation helpers (examples/cfd/validation/jbc) on closed-form cases."""

from __future__ import annotations

import importlib.util
import math
from pathlib import Path

import numpy as np
import pytest

HERE = Path(__file__).resolve().parents[2] / "examples" / "cfd" / "validation" / "jbc"


def _load(name: str):
    spec = importlib.util.spec_from_file_location(name, HERE / f"{name}.py")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


geo = _load("jbc_geometry")
case = _load("jbc_case")
post = _load("jbc_post")


def _box(lx=4.0, by=1.0, z0=-0.5, z1=0.5):
    """Closed box x 0..lx, y -by/2..by/2, z z0..z1 as outward triangles."""
    x = [0, lx]
    y = [-by / 2, by / 2]
    z = [z0, z1]
    v = np.array([[x[i], y[j], z[k]] for i in (0, 1) for j in (0, 1) for k in (0, 1)], float)
    q = [(0, 1, 3, 2), (4, 6, 7, 5), (0, 4, 5, 1), (2, 3, 7, 6), (0, 2, 6, 4), (1, 5, 7, 3)]
    f = np.array([t for a, b, c, d in q for t in ((a, b, c), (a, c, d))])
    return v, geo.orient_outward(v, f)


def test_box_hydrostatics():
    v, f = _box()
    assert geo.topology(f)["closed"]
    assert geo.signed_volume(v, f) == pytest.approx(4.0)
    vol, wsa = geo.clip_below(v, f, 0.0)
    assert vol == pytest.approx(2.0)
    assert wsa == pytest.approx(4.0 + 2 * 4 * 0.5 + 2 * 1 * 0.5)
    wp = geo.waterplane(v, f, xc=2.0)
    assert wp["Awp_m2"] == pytest.approx(4.0)
    assert wp["xF_m"] == pytest.approx(2.0)
    assert wp["IL_m4"] == pytest.approx(1.0 * 4.0**3 / 12)


def test_fill_hole_restores_closed_surface():
    v, f = _box()
    g, _ = geo.weld(v[f][2:], tol=1e-9), None  # drop one face (two triangles)
    v2, f2 = g
    assert geo.topology(f2)["open_edges"] == 4
    v3, f3, info = geo.fill_holes(v2, f2)
    assert info["loops"] == 1 and geo.topology(f3)["closed"]


def test_grid_family_is_systematic():
    p = {g: case.plan(g) for g in ("coarse", "medium", "fine")}
    r = math.sqrt(2.0)
    assert p["coarse"]["h0_m"] / p["medium"]["h0_m"] == pytest.approx(r)
    assert p["medium"]["h0_m"] / p["fine"]["h0_m"] == pytest.approx(r)
    # wall-function near-wall spacing is the same on every grid (ITTC 7.5-03-01-01)
    assert len({round(p[g]["first_layer_m"], 9) for g in p}) == 1
    assert p["medium"]["Fr"] == pytest.approx(0.142, abs=5e-4)
    assert p["medium"]["Re"] == pytest.approx(7.46e6, rel=2e-3)


def test_xing_stern_monotonic():
    # S = S0 + a h^2 with r = sqrt(2): observed order 2, P = 1, FS = 1.6
    r, s0, a = math.sqrt(2), 4.0, 0.1
    s = [s0 + a * (r**k) ** 2 for k in range(3)]
    out = post.xing_stern_ug(s[1] - s[0], s[2] - s[1], r, s[0])
    assert out["convergence"] == "monotonic"
    assert out["p"] == pytest.approx(2.0)
    assert out["S_C"] == pytest.approx(s0)
    assert out["FS"] == pytest.approx(1.6)


def test_xing_stern_oscillatory_flagged():
    out = post.xing_stern_ug(0.01, -0.02, math.sqrt(2), 4.0)
    assert out["convergence"] == "oscillatory"


def test_xing_stern_zero_e32_is_undefined():
    """#6339: e32 = 0 raised ZeroDivisionError; study.uncertainty calls it undefined."""
    out = post.xing_stern_ug(0.1, 0.0, math.sqrt(2), 4.0)
    assert out == {"R": None, "convergence": "undefined", "UG_pct_S1": None}


def test_xing_stern_no_change():
    out = post.xing_stern_ug(np.int32(0), np.int64(0), math.sqrt(2), 4.0)
    assert out["convergence"] == "no change"
    assert out["UG"] == 0.0


@pytest.mark.parametrize("args", [
    (float("nan"), 0.1, math.sqrt(2), 4.0),
    (0.1, float("inf"), math.sqrt(2), 4.0),
    (0.025, 0.1, float("nan"), 4.0),
    (0.025, 0.1, 1.0, 4.0),
    (0.025, 0.1, math.sqrt(2), float("nan")),
])
def test_xing_stern_refuses_non_finite_or_unit_ratio(args):
    """#6339: NaN e21 was labelled 'oscillatory divergence'."""
    with pytest.raises(ValueError):
        post.xing_stern_ug(*args)


def test_xing_stern_zero_s1_gives_no_percentage():
    out = post.xing_stern_ug(0.025, 0.1, 2.0, 0.0)
    assert out["convergence"] == "monotonic"
    assert out["UG_pct_S1"] is None
