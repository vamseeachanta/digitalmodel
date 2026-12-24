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


@pytest.mark.parametrize(
    "p, fs, ug_pct",
    [
        # P = p/2 = 0.75: FS = 2.45 - 0.85 P = 1.8125; S = 4 + 0.1 h^1.5 gives
        # delta_RE = 0.1, U_G = 0.18125 and U_G/S1 = 0.18125/4.1 = 4.42073 %.
        (1.5, 1.8125, 100 * 0.18125 / 4.1),
        # P = 1.5: FS = 16.4 P - 14.8 = 9.8; S = 4 + 0.1 h^3 gives delta_RE = 0.1,
        # U_G = 0.98 and U_G/S1 = 0.98/4.1 = 23.9024 %.
        (3.0, 9.8, 100 * 0.98 / 4.1),
    ],
)
def test_xing_stern_factor_of_safety_off_the_asymptotic_range(p, fs, ug_pct):
    # At P = 1 both FS branches give 1.6, so the case above cannot detect a wrong
    # 2.45 or 14.8. Coefficients as in Xing and Stern (2010); assumed, not
    # confirmed from a second source.
    r = math.sqrt(2)
    s = [4.0 + 0.1 * (r**k) ** p for k in range(3)]
    out = post.xing_stern_ug(s[1] - s[0], s[2] - s[1], r, s[0])
    assert out["p"] == pytest.approx(p, rel=1e-9)
    assert out["delta_RE"] == pytest.approx(0.1, rel=1e-9)
    assert out["FS"] == pytest.approx(fs, rel=1e-9)
    assert out["UG_pct_S1"] == pytest.approx(ug_pct, rel=1e-9)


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


def _grid_row(ct, h, cf=None):
    return {"CT": ct, "CF": 0.003 + 0.01 * h if cf is None else cf, "CP": 0.001 * h,
            "h0_m": h, "h_cells_m": h}


@pytest.mark.parametrize("ct_fine", [float("nan"), np.float64("nan")])
def test_grid_study_nan_coefficient_is_not_established(ct_fine):
    """#6525 after-merge read: a NaN CT made xing_stern_ug raise inside grid_study."""
    gs = post.grid_study({"fine": _grid_row(ct_fine, 0.01), "medium": _grid_row(4.3e-3, 0.02),
                          "coarse": _grid_row(4.4e-3, 0.04)})
    assert gs["status"] == "computed"
    xs = gs["CT"]["xing_stern"]
    assert xs["convergence"].startswith("not established")
    assert xs["UG_pct_S1"] is None
    assert gs["CF"]["xing_stern"]["convergence"] == "monotonic"


def test_grid_study_equal_medium_fine_spacing_is_not_established():
    """r = h_medium / h_fine = 1 is refused by xing_stern_ug; grid_study reports it."""
    gs = post.grid_study({"fine": _grid_row(4.2e-3, 0.02), "medium": _grid_row(4.3e-3, 0.02),
                          "coarse": _grid_row(4.4e-3, 0.04)})
    assert gs["CT"]["xing_stern"]["UG_pct_S1"] is None
    assert gs["CT"]["xing_stern"]["convergence"].startswith("not established")


@pytest.mark.parametrize("cf_medium", [1e-4, np.float64(1e-4)])
def test_grid_study_zero_fine_value_gives_no_eps12_percentage(cf_medium):
    """CF fine 0: eps12 % of S1 divided by zero. CF = [0, 1e-4, 5e-4] is monotonic, R = 0.25."""
    gs = post.grid_study({"fine": _grid_row(4.2e-3, 0.01, cf=0.0),
                          "medium": _grid_row(4.3e-3, 0.02, cf=cf_medium),
                          "coarse": _grid_row(4.4e-3, 0.04, cf=5e-4)})
    cf = gs["CF"]
    assert cf["eps12_pct_S1"] is None
    assert cf["xing_stern"]["convergence"] == "monotonic"
    assert cf["xing_stern"]["UG_pct_S1"] is None
    # e21 = 1e-4, e32 = 4e-4, p = ln 4 / ln 2 = 2, delta_RE = 1e-4 / 3
    assert cf["xing_stern"]["delta_RE"] == pytest.approx(1e-4 / 3)


def test_grid_study_numpy_int_coefficients():
    """NumPy integer coefficients: S = [1, 2, 6], e21 = 1, e32 = 4, eps12 = 100 %."""
    gs = post.grid_study({"fine": _grid_row(np.int64(1), 0.01), "medium": _grid_row(np.int32(2), 0.02),
                          "coarse": _grid_row(np.int64(6), 0.04)})
    ct = gs["CT"]
    assert ct["eps12_pct_S1"] == pytest.approx(100.0)
    assert ct["xing_stern"]["p"] == pytest.approx(2.0)
    # P = 1, FS = 1.6, delta_RE = 1/3, UG = 0.5333, 53.33 % of S1 = 1
    assert ct["xing_stern"]["UG_pct_S1"] == pytest.approx(160 / 3)


def test_grid_study_fully_missing_coefficient_column():
    """A run with no CP column at all: KeyError, as before; not hidden as a result."""
    rows = {g: _grid_row(4.2e-3, h) for g, h in (("fine", 0.01), ("medium", 0.02), ("coarse", 0.04))}
    for row in rows.values():
        del row["CP"]
    with pytest.raises(KeyError):
        post.grid_study(rows)
