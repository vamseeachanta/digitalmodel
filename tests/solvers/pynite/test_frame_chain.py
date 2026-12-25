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
    """PyNite 2.0.2 forms E*J in the caller's int32 and wraps; the inputs are cast first."""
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


PIN = (True, True, True, False, False, False)
H_PORTAL = 10000.0
PORTAL = {"A": (0.0, 0.0, 0.0), "B": (0.0, 4000.0, 0.0), "C": (6000.0, 4000.0, 0.0),
          "D": (6000.0, 0.0, 0.0)}
PORTAL_MEMBERS = {"c1": ("A", "B"), "bm": ("B", "C"), "c2": ("D", "C")}


def _about_y(xyz, degrees):
    c, s = math.cos(math.radians(degrees)), math.sin(math.radians(degrees))
    return {k: (c * x + s * z, y, -s * x + c * z) for k, (x, y, z) in xyz.items()}


def _skew_tip():
    u = np.array([1.0, 0.7, 0.3])
    return tuple(L * u / np.linalg.norm(u))


def _axial(tip, force):
    """Loads at B of a member from the origin to ``tip``: ``force`` along the member."""
    u = np.array(tip, dtype=float) / np.linalg.norm(tip)
    return [("B", d, force * c) for d, c in zip(("FX", "FY", "FZ"), u) if c != 0.0]


# Three legs from the ground (y = 0) to the apex C.
TRIPOD = {"A": (0.0, 0.0, 0.0), "B": (4000.0, 0.0, 0.0), "D": (2000.0, 0.0, 3000.0),
          "C": (2000.0, 4000.0, 1000.0)}
TRIPOD_MEMBERS = {"a": ("A", "C"), "b": ("B", "C"), "d": ("D", "C")}


@pytest.mark.parametrize("model", [
    # Pinned skew member: PyNite returns finite numbers near 1e15, out of balance.
    dict(nodes={"A": (0.0, 0.0, 0.0), "B": _skew_tip()}, supports={"A": PIN},
         nodal_loads=[("B", "FY", -P)]),
    # The portal below on pinned bases, turned 30 degrees about Y.
    dict(nodes=_about_y(PORTAL, 30.0), members=PORTAL_MEMBERS,
         supports={"A": PIN, "D": PIN}, nodal_loads=[("B", "FX", H_PORTAL)]),
    # Axis-aligned pinned portal under an out-of-plane load.
    dict(nodes=PORTAL, members=PORTAL_MEMBERS, supports={"A": PIN, "D": PIN},
         nodal_loads=[("B", "FZ", H_PORTAL)]),
    # Straight pinned cantilever, all supports free, free twist at the root:
    # PyNite returns NaN with only a MatrixRankWarning.
    dict(supports={"A": PIN}, nodal_loads=[("B", "FY", -P)]),
    dict(supports={"A": (False,) * 6}),
    dict(supports={"A": (True, True, True, False, True, True)}),
    # Zero loads on a mechanism still give NaN.
    dict(supports={"A": PIN}, nodal_loads=[]),
    # The loads below leave the free motion unexcited, so K D = P is consistent and
    # the result balances; only the geometric restraint check refuses them.
    # Pinned skew strut under an axial load: free to swing about A.
    dict(nodes={"A": (0.0, 0.0, 0.0), "B": _skew_tip()}, supports={"A": PIN},
         nodal_loads=_axial(_skew_tip(), -P)),
    # Pinned portal turned 30 degrees about Y, loaded in its own plane: free to
    # rotate about the line through the pins.
    dict(nodes=_about_y(PORTAL, 30.0), members=PORTAL_MEMBERS,
         supports={"A": PIN, "D": PIN},
         nodal_loads=[("B", "FX", H_PORTAL * math.cos(math.radians(30.0))),
                      ("B", "FZ", -H_PORTAL * math.sin(math.radians(30.0)))]),
    # Axis-aligned pinned portal loaded in plane: the same free rotation about A-D.
    dict(nodes=PORTAL, members=PORTAL_MEMBERS, supports={"A": PIN, "D": PIN},
         nodal_loads=[("B", "FX", H_PORTAL)]),
    # Tripod on two pins, loaded at the apex along A-B: free to rotate about A-B.
    dict(nodes=TRIPOD, members=TRIPOD_MEMBERS, supports={"A": PIN, "B": PIN},
         nodal_loads=[("C", "FX", H_PORTAL)]),
    # A node that no member reaches and no support holds.
    dict(nodes={"A": (0.0, 0.0, 0.0), "B": (L, 0.0, 0.0), "F": (0.0, L, 0.0)}),
], ids=["pinned-skew", "pinned-portal-30deg", "pinned-portal-FZ", "pinned-straight",
        "all-free", "free-twist", "pinned-no-load", "pinned-skew-axial",
        "pinned-portal-30deg-in-plane", "pinned-portal-FX", "tripod-two-pins",
        "unconnected-free-node"])
def test_mechanisms_are_refused(model):
    """Supports that leave a rigid-body motion free must raise, not return numbers."""
    pytest.importorskip("Pynite")
    with pytest.raises(ValueError, match="mechanism"):
        solve_frame(**_cantilever(**model))


def test_mechanism_is_refused_before_pynite_is_imported(monkeypatch):
    """The restraint check is geometric: it needs no solve, so no PyNite."""
    import sys

    monkeypatch.setitem(sys.modules, "Pynite", None)  # import Pynite now fails
    with pytest.raises(ValueError, match="mechanism"):
        solve_frame(**_cantilever(supports={"A": PIN}, nodal_loads=_axial((L, 0, 0), -P)))


def _balance(out, nodes, loads):
    """Return |sum F| and |sum M about the origin| of loads plus reactions."""
    f, m = np.zeros(3), np.zeros(3)
    for node, direction, value in loads:
        vec = np.zeros(6)
        vec["FX FY FZ MX MY MZ".split().index(direction)] = value
        f += vec[:3]
        m += vec[3:] + np.cross(nodes[node], vec[:3])
    for node, r in out["reactions"].items():
        vec = np.array([r[d] for d in ("FX", "FY", "FZ", "MX", "MY", "MZ")])
        f += vec[:3]
        m += vec[3:] + np.cross(nodes[node], vec[:3])
    return np.linalg.norm(f), np.linalg.norm(m)


@pytest.mark.parametrize("model", [
    dict(nodes={"A": (0.0, 0.0, 0.0), "B": _skew_tip()}, nodal_loads=[("B", "FY", -P)]),
    dict(nodes=_about_y(PORTAL, 30.0), members=PORTAL_MEMBERS,
         supports={"A": FIXED, "D": FIXED}, nodal_loads=[("B", "FX", H_PORTAL)]),
    # Pinned portal with DZ held at B: the rotation about A-D is stopped.
    dict(nodes=PORTAL, members=PORTAL_MEMBERS,
         supports={"A": PIN, "D": PIN, "B": (False, False, True, False, False, False)},
         nodal_loads=[("B", "FX", H_PORTAL)]),
    # Tripod on three pins that are not on one line.
    dict(nodes=TRIPOD, members=TRIPOD_MEMBERS,
         supports={"A": PIN, "B": PIN, "D": PIN}, nodal_loads=[("C", "FX", H_PORTAL)]),
], ids=["fixed-skew", "fixed-portal-30deg", "pinned-portal-FX-DZ-held-at-B",
        "tripod-three-pins"])
def test_stable_models_pass_the_balance_check(model):
    pytest.importorskip("Pynite")
    args = _cantilever(**model)
    out = solve_frame(**args)
    f, m = _balance(out, args["nodes"], args["nodal_loads"])
    assert f <= 1e-9 * 2e4 and m <= 1e-9 * 2e4 * 1e4


def test_skew_fixed_cantilever_tip_matches_closed_form():
    """Fixed skew cantilever under FY: DY = 6.826667 (1 - c^2) + 0.064 c^2 = 4.729384 mm.

    c = 0.7 / sqrt(1.58) = 0.556890 is the member's Y direction cosine (Iy = Iz).
    """
    pytest.importorskip("Pynite")
    out = solve_frame(**_cantilever(nodes={"A": (0.0, 0.0, 0.0), "B": _skew_tip()},
                                    nodal_loads=[("B", "FY", -P)]))
    tip = out["displacements"]["B"]
    # Bending takes the load component normal to the member; axial strain adds
    # the component along it: P L / (E A) times the Y direction cosine squared.
    uy = _skew_tip()[1] / L
    bend = P * L**3 / (3 * E * IZ) * (1 - uy**2)
    axial = P * L / (E * A) * uy**2
    assert -tip["DY"] == pytest.approx(bend + axial, rel=1e-9)


def test_simply_supported_beam_with_twist_held_is_accepted():
    """Pin plus roller, twist held at the pin: midspan v = P L^3 / (48 E I) = 0.426667 mm."""
    pytest.importorskip("Pynite")
    out = solve_frame(**_cantilever(
        nodes={"A": (0.0, 0.0, 0.0), "C": (L / 2, 0.0, 0.0), "B": (L, 0.0, 0.0)},
        members={"M1": ("A", "C"), "M2": ("C", "B")},
        supports={"A": (True, True, True, True, False, False),
                  "B": (False, True, True, False, False, False)},
        nodal_loads=[("C", "FY", -P)],
    ))
    assert out["displacements"]["C"]["DY"] == pytest.approx(-0.4266667, rel=1e-6)
    assert out["displacements"]["C"]["DY"] == pytest.approx(-P * L**3 / (48 * E * IZ), rel=1e-9)


def test_zero_loads_on_a_stable_model_return_zeros():
    pytest.importorskip("Pynite")
    out = solve_frame(**_cantilever(nodal_loads=[]))
    assert all(v == 0.0 for table in ("displacements", "reactions")
               for d in out[table].values() for v in d.values())


@pytest.mark.parametrize("tip, load, inertia", [
    ((L, 0.0, 0.0), "FY", "Iz"), ((L, 0.0, 0.0), "FZ", "Iy"),
    ((0.0, L, 0.0), "FX", "Iz"), ((0.0, L, 0.0), "FZ", "Iy"),
    ((0.0, 0.0, L), "FX", "Iy"), ((0.0, 0.0, L), "FY", "Iz"),
])
def test_iy_and_iz_follow_pynite_default_member_axes(tip, load, inertia):
    """Iy = 1e9, Iz = 4e9: the tip deflection names the second moment used."""
    pytest.importorskip("Pynite")
    props = {"Iy": 1.0e9, "Iz": 4.0e9}
    out = solve_frame(**_cantilever(nodes={"A": (0.0, 0.0, 0.0), "B": tip},
                                    nodal_loads=[("B", load, -P)], **props))
    dof = "D" + load[1]
    expected = -P * L**3 / (3 * E * props[inertia])  # 13.6533 mm (Iy) or 3.41333 mm (Iz)
    assert out["displacements"]["B"][dof] == pytest.approx(expected, rel=1e-9)


@pytest.mark.parametrize("model", [
    # Fixed portal with A = 1e14 beside I = 2e9: PyNite's result is out of balance.
    dict(nodes=PORTAL, members=PORTAL_MEMBERS, supports={"A": FIXED, "D": FIXED},
         nodal_loads=[("B", "FX", H_PORTAL)], A=1.0e14),
    # Cantilever with a 0.01 mm tail, 800000 times shorter than the main member.
    # Its imbalance is of the order of the load on every platform; a 1 mm tail
    # sits at round-off level and passed or failed by CPU (refused on aarch64,
    # accepted on the x86 CI runner).
    dict(nodes={"A": (0.0, 0.0, 0.0), "B": (L, 0.0, 0.0), "C": (L + 0.01, 0.0, 0.0)},
         members={"m": ("A", "B"), "t": ("B", "C")}, nodal_loads=[("C", "FY", -P)]),
], ids=["portal-A-1e14", "cantilever-0.01mm-tail"])
def test_ill_conditioned_stable_models_are_refused_as_such(model):
    """Restrained but too ill-conditioned: the message names conditioning, not supports."""
    pytest.importorskip("Pynite")
    with pytest.raises(ValueError, match="ill-conditioned"):
        solve_frame(**_cantilever(**model))


def _three_pin_skew_beam(offset=0.0, decimals=None):
    """A-Q1-D-Q2-B, 8000 mm along (1, 0.7, 0.3), pinned at A, D and B, FY at Q1, Q2.

    Only the middle pin's offset from the A-B line (along u x Z) holds the twist.
    """
    u = np.array([1.0, 0.7, 0.3]) / math.sqrt(1.58)
    n = np.cross(u, [0.0, 0.0, 1.0])
    n /= np.linalg.norm(n)
    pts = {k: u * s for k, s in zip(("A", "Q1", "D", "Q2", "B"), (0, 2000, 4000, 6000, 8000))}
    pts["D"] = pts["D"] + offset * n
    if decimals is not None:
        pts = {k: np.round(v, decimals) for k, v in pts.items()}
    return dict(
        nodes={k: tuple(float(c) for c in v) for k, v in pts.items()},
        members={"m1": ("A", "Q1"), "m2": ("Q1", "D"), "m3": ("D", "Q2"), "m4": ("Q2", "B")},
        supports={"A": PIN, "D": PIN, "B": PIN},
        nodal_loads=[("Q1", "FY", -P), ("Q2", "FY", -P)],
    )


@pytest.mark.parametrize("model", [
    # Smallest singular value 2.0e-8: PyNite's Q1.DY is -0.02436 against an exact
    # rational solve of its own stiffness of -0.02893 (16 % off), and it balances.
    _three_pin_skew_beam(offset=1e-4),
    # The straight line exported at 4 decimals (9.8e-9): -0.327 against -0.217.
    _three_pin_skew_beam(decimals=4),
], ids=["middle-pin-1e-4mm-off-line", "pin-line-rounded-4-decimals"])
def test_near_mechanisms_are_refused(model):
    """Supports that barely hold a rigid motion give wrong numbers, so they are refused."""
    with pytest.raises(ValueError, match="mechanism"):
        solve_frame(**_cantilever(**model))


def test_three_pin_skew_beam_with_a_clear_offset_is_accepted():
    """0.1 mm offset (smallest singular value 2.0e-5): Q1.DY = -0.0261342 mm, exact to 1.2e-7."""
    pytest.importorskip("Pynite")
    out = solve_frame(**_cantilever(**_three_pin_skew_beam(offset=0.1)))
    assert out["displacements"]["Q1"]["DY"] == pytest.approx(-0.02613415101, rel=1e-5)
