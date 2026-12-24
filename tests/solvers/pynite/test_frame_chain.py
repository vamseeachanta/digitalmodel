"""PyNite frame chain (#4180): input checks run without PyNite; solves skip without it."""

import math

import numpy as np
import pytest

from digitalmodel.solvers.pynite import solve_frame

# Cantilever along X, tip load in -Y, N and mm. Closed forms (Euler-Bernoulli):
# v = P L^3 / (3 E Iz), theta = P L^2 / (2 E Iz), twist = T L / (G J).
L, P, T = 8000.0, 16000.0, 1.0e6
E, G, A, IY, IZ, J = 200000.0, 80000.0, 1.0e4, 2.0e9, 2.0e9, 1.0e8
FIXED = (True,) * 6


def _cantilever(**overrides):
    args = dict(
        nodes={"A": (0.0, 0.0, 0.0), "B": (L, 0.0, 0.0)},
        members={"M": ("A", "B")},
        supports={"A": FIXED},
        nodal_loads=[("B", "FY", -P), ("B", "MX", T)],
        E=E, G=G, A=A, Iy=IY, Iz=IZ, J=J,
    )
    args.update(overrides)
    return args


@pytest.mark.parametrize("bad", [
    float("nan"), float("inf"), None, True, np.bool_(True), 1 + 0j,
    "200000", np.timedelta64(1, "s"), np.ma.masked, 0.0, -1.0,
])
@pytest.mark.parametrize("name", ["E", "G", "A", "Iy", "Iz", "J"])
def test_section_properties_refuse_bad_values(name, bad):
    with pytest.raises((TypeError, ValueError)):
        solve_frame(**_cantilever(**{name: bad}))


@pytest.mark.parametrize("bad", [float("nan"), None, True, "1", np.ma.masked, 1j])
def test_coordinates_and_loads_refuse_bad_values(bad):
    with pytest.raises((TypeError, ValueError)):
        solve_frame(**_cantilever(nodes={"A": (0.0, 0.0, 0.0), "B": (L, bad, 0.0)}))
    with pytest.raises((TypeError, ValueError)):
        solve_frame(**_cantilever(nodal_loads=[("B", "FY", bad)]))


@pytest.mark.parametrize("overrides", [
    {"nodes": {}},
    {"nodes": {"A": (0.0, 0.0), "B": (L, 0.0, 0.0)}},
    {"members": {}},
    {"members": {"M": ("A", "C")}},
    {"members": {"M": ("A", "A")}},
    {"nodes": {"A": (0.0, 0.0, 0.0), "B": (0.0, 0.0, 0.0)}},
    {"supports": {}},
    {"supports": {"C": FIXED}},
    {"supports": {"A": (1, 1, 1, 1, 1, 1)}},
    {"supports": {"A": (True,) * 5}},
    {"nodal_loads": [("B", "FW", 1.0)]},
    {"nodal_loads": [("C", "FY", 1.0)]},
])
def test_malformed_models_refused(overrides):
    with pytest.raises((TypeError, ValueError)):
        solve_frame(**_cantilever(**overrides))


def test_numpy_bool_support_flags_accepted_before_solve():
    """np.bool_ flags pass the check; only the solve needs PyNite."""
    pytest.importorskip("Pynite")
    out = solve_frame(**_cantilever(supports={"A": (np.bool_(True),) * 6}))
    assert out["displacements"]["B"]["DY"] == pytest.approx(-P * L**3 / (3 * E * IZ), rel=1e-9)


def _check_cantilever(out):
    tip = out["displacements"]["B"]
    assert tip["DY"] == pytest.approx(-P * L**3 / (3 * E * IZ), rel=1e-9)  # -6.8267 mm
    assert tip["RZ"] == pytest.approx(-P * L**2 / (2 * E * IZ), rel=1e-9)
    assert tip["RX"] == pytest.approx(T * L / (G * J), rel=1e-9)
    root = out["reactions"]["A"]
    assert root["FY"] == pytest.approx(P, rel=1e-9)
    assert root["MZ"] == pytest.approx(P * L, rel=1e-9)
    assert root["MX"] == pytest.approx(-T, rel=1e-9)
    assert out["solver"] == "PyNiteFEA" and out["version"]


def test_cantilever_matches_closed_form():
    pytest.importorskip("Pynite")
    _check_cantilever(solve_frame(**_cantilever()))


def test_int32_inputs_are_cast_before_pynite_forms_products():
    """PyNite 3.3.0 forms E*Iz in the caller's int32 and wraps (PR #5981)."""
    pytest.importorskip("Pynite")
    i32 = np.int32
    out = solve_frame(**_cantilever(
        nodes={"A": (i32(0), i32(0), i32(0)), "B": (i32(8000), i32(0), i32(0))},
        nodal_loads=[("B", "FY", i32(-16000)), ("B", "MX", i32(1000000))],
        E=i32(200000), G=i32(80000), A=i32(10000), Iy=np.int64(2_000_000_000),
        Iz=np.int64(2_000_000_000), J=i32(100000000),
    ))
    _check_cantilever(out)
    assert all(math.isfinite(v) for d in out["displacements"].values() for v in d.values())


def test_portal_frame_sway_matches_slope_deflection():
    """Fixed-base portal, lateral load H at the left knee, equal I everywhere.

    Slope-deflection with axially rigid members (A = 1e12 here) gives
    sway = H h^3 (3k + 2) / (12 E I (6k + 1)), k = (I/w) / (I/h) = h/w.
    h = 4000, w = 6000, H = 1e4: k = 2/3, sway = H h^3 / (15 E I) = 0.10667 mm.
    """
    pytest.importorskip("Pynite")
    h, w, H = 4000.0, 6000.0, 10000.0
    out = solve_frame(**_cantilever(
        nodes={"A": (0, 0, 0), "B": (0, h, 0), "C": (w, h, 0), "D": (w, 0, 0)},
        members={"c1": ("A", "B"), "bm": ("B", "C"), "c2": ("D", "C")},
        supports={"A": FIXED, "D": FIXED},
        nodal_loads=[("B", "FX", H)], A=1.0e12,
    ))
    k = h / w
    sway = H * h**3 * (3 * k + 2) / (12 * E * IZ * (6 * k + 1))
    assert sway == pytest.approx(0.1066667, rel=1e-6)
    for knee in ("B", "C"):
        assert out["displacements"][knee]["DX"] == pytest.approx(sway, rel=1e-6)
    rx = out["reactions"]
    assert rx["A"]["FX"] + rx["D"]["FX"] == pytest.approx(-H, rel=1e-6)
