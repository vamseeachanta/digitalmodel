"""Matched cases: MoorDyn 2.7.2 against the repository catenary (#5778, pilot P15).

Each case gives MoorDyn and ``marine_ops.marine_analysis.catenary`` the same
input and compares the same quantity. Report:
``docs/oss-landscape/moordyn-matched-cases.md``.

Comparators:

* Hand calculation: the elastic catenary equations (Irvine, *Cable
  Structures*, 1981; Jonkman, NREL/TP-500-41958, 2007, Sec. 2.5, printed
  pp. 39-40: suspended line (2-35); line on the bed (2-37a,b) with zero bed
  friction and the unstretched bed length (2-38)), solved here with
  ``scipy.optimize.fsolve`` independently of the repository solver.
* Published static and dynamic values: Low and Langley, "Dynamic Analysis of
  a Flexible Hanging Riser in the Time and Frequency Domain", OMAE2006-92171.
  The tension curves are as digitised in MoorDyn's test suite
  (``tests/fixtures/moordyn/low_langley_2006/README.md``). Static fairlead
  (11.40, 45.71) kN and anchor (-11.40, 24.04) kN, as tabulated in the paper
  and checked by MoorDyn's test with a 0.2 kN criterion.

Line data for chain and wire: MoorPy 1.3.0 ``library/MoorProps_default.yaml``
(BSD-3-Clause), 76 mm nominal diameter, read once and written out below.
These are generic library curves, not a supplier's catalogue values.

Tests that run MoorDyn skip when the optional package is absent; the hand
calculation tests always run.
"""

from __future__ import annotations

import csv
import math
import tempfile
from pathlib import Path

import numpy as np
import pytest
from scipy.optimize import fsolve

from digitalmodel.marine_ops.marine_analysis.catenary.solver import CatenaryInput, CatenarySolver
from digitalmodel.subsea.mooring_analysis import moordyn_adapter as md
from digitalmodel.subsea.mooring_analysis.models import LineType, MooringLineProperties

FIXTURE = Path(__file__).resolve().parents[2] / "fixtures/moordyn/low_langley_2006"
RHO_SW = 1025.0  # kg/m^3, MoorPy library basis


# --------------------------------------------------------------------------- comparators
def hand_catenary(length, span, rise, w, ea, *, grounded):
    """Elastic catenary, fairlead H and V (N), by direct solution of the closed form.

    Suspended (both ends free of the bed):
        X = H/w [asinh(V/H) - asinh(Va/H)] + H L / EA
        Z = H/w [sqrt(1+(V/H)^2) - sqrt(1+(Va/H)^2)] + (V L - w L^2 / 2) / EA,
        Va = V - w L.
    Grounded, frictionless bed, LB = L - V/w on the bed:
        X = LB + H/w asinh(V/H) + H L / EA
        Z = H/w [sqrt(1+(V/H)^2) - 1] + V^2 / (2 EA w).
    """
    def residual(v):
        h, vf = v
        if grounded:
            x = length - vf / w + h / w * math.asinh(vf / h) + h * length / ea
            z = h / w * (math.sqrt(1 + (vf / h) ** 2) - 1) + vf**2 / (2 * ea * w)
        else:
            va = vf - w * length
            x = h / w * (math.asinh(vf / h) - math.asinh(va / h)) + h * length / ea
            z = (h / w * (math.sqrt(1 + (vf / h) ** 2) - math.sqrt(1 + (va / h) ** 2))
                 + (vf * length - w * length**2 / 2) / ea)
        return [x - span, z - rise]

    guess = [w * length / 4, w * length * (0.5 if grounded else 0.6)]
    h, vf = fsolve(residual, guess, xtol=1e-13)
    assert max(abs(r) for r in residual((h, vf))) < 1e-6
    if grounded:
        assert length - vf / w > 0.0, "line does not reach the bed"
    return h, vf


def repo_catenary(length, span, rise, w, ea, *, depth=None):
    res = CatenarySolver(tolerance=1e-10).solve(CatenaryInput(
        length=length, horizontal_span=span, vertical_span=rise,
        weight_per_length=w, ea_stiffness=ea, water_depth=depth))
    assert res.converged
    return res


# --------------------------------------------------------------------------- chain and wire
# MoorPy 1.3.0 MoorProps_default.yaml, d = 76 mm: m (kg/m), volume-equivalent
# diameter (m), EA (N), normal/axial Cd and Ca.
LINES = {
    "chain": dict(line_type=LineType.CHAIN, m=115.52, d_vol=0.1368, ea=494408348.2432,
                  hydro=(1.333, 1.0, 0.639, 0.5), length=800.0, span=760.0, rise=150.0,
                  grounded=True),
    "wire": dict(line_type=LineType.WIRE, m=30.572368, d_vol=0.08968, ea=560849600.0,
                 hydro=(1.021, 0.0, 0.0, 0.0), length=500.0, span=470.0, rise=150.0,
                 grounded=False),
}


def submerged_weight(case):
    return (case["m"] - RHO_SW * math.pi * case["d_vol"] ** 2 / 4.0) * md.G


def moordyn_line(name):
    c = LINES[name]
    w = submerged_weight(c)
    props = MooringLineProperties(c["line_type"], c["length"], 76.0, 1.0, w / md.G, c["ea"] / 1e3,
                                  name=name)
    hydro = md.HydroCoefficients(*c["hydro"], "MoorPy 1.3.0 MoorProps_default.yaml, 76 mm")
    return md.MoorDynLine(props, c["span"], c["rise"], c["rise"], c["d_vol"], hydro, RHO_SW)


@pytest.mark.parametrize("name", sorted(LINES))
def test_repository_catenary_matches_hand_calculation(name):
    c = LINES[name]
    w = submerged_weight(c)
    h, v = hand_catenary(c["length"], c["span"], c["rise"], w, c["ea"], grounded=c["grounded"])
    res = repo_catenary(c["length"], c["span"], c["rise"], w, c["ea"], depth=c["rise"])
    assert res.horizontal_tension == pytest.approx(h, rel=1e-8)
    assert res.vertical_tension_fairlead == pytest.approx(v, rel=1e-8)
    assert (res.touchdown_distance is not None and res.touchdown_distance > 0) == c["grounded"]


# Recorded MoorDyn 2.7.2 results, 80 segments, relative to the repository (pilot P15 run).
STATIC_RECORD = {"chain": (402.0558, 549.6846), "wire": (184.1170, 219.5600)}  # H, T in kN


@pytest.mark.parametrize("name", sorted(LINES))
def test_moordyn_static_tension_and_shape_match_repository(name):
    pytest.importorskip("moordyn")
    c = LINES[name]
    line = moordyn_line(name)
    w = submerged_weight(c)
    res = repo_catenary(c["length"], c["span"], c["rise"], w, c["ea"], depth=c["rise"])
    out = md.static_fairlead_load(line, segments=80)
    assert out["H_kn"] == pytest.approx(res.horizontal_tension / 1e3, rel=5e-4)
    assert out["T_kn"] == pytest.approx(res.total_tension_fairlead / 1e3, rel=5e-4)
    h_rec, t_rec = STATIC_RECORD[name]
    assert out["H_kn"] == pytest.approx(h_rec, rel=2e-4)
    assert out["T_kn"] == pytest.approx(t_rec, rel=2e-4)
    dz = check_static_shape(out["node_xz_m"], res, c, segments=80)
    assert dz == pytest.approx(STATIC_SHAPE_RECORD[name], abs=0.002)


# Recorded largest interior node-height difference at 80 segments, m.
STATIC_SHAPE_RECORD = {"chain": 0.019, "wire": 0.007}


def check_static_shape(node_xz, res, c, *, segments: int) -> float:
    """Check the MoorDyn line shape against the repository profile.

    Both end nodes are prescribed, so the comparison is only informative on
    the interior: require ``segments + 1`` finite nodes ordered from anchor to
    fairlead, and compare every interior node height with the repository
    profile at the same horizontal position. Returns the largest interior
    height difference, m.
    """
    segments = int(segments)
    nodes = np.asarray(node_xz, dtype=float)
    assert nodes.shape == (segments + 1, 2), f"expected {segments + 1} nodes, got {nodes.shape}"
    assert np.isfinite(nodes).all(), "nonfinite node position"
    assert np.all(np.diff(nodes[:, 0]) > 0.0), "nodes not ordered from anchor to fairlead"
    assert nodes[0] == pytest.approx([0.0, 0.0], abs=1e-9)
    assert nodes[-1] == pytest.approx([c["span"], c["rise"]], abs=1e-9)
    shape_x = np.asarray(res.shape_x, dtype=float)
    shape_z = np.asarray(res.shape_y, dtype=float)
    assert np.isfinite(shape_x).all() and np.isfinite(shape_z).all()
    assert shape_x[0] == pytest.approx(0.0, abs=1e-6)
    assert shape_x[-1] == pytest.approx(c["span"], rel=1e-9)
    interior = nodes[1:-1]
    dz = float(np.max(np.abs(interior[:, 1] - np.interp(interior[:, 0], shape_x, shape_z))))
    assert dz < 0.05  # m
    return dz


# --------------------------------------------------------------------------- Low and Langley
LL = dict(length=170.0, span=100.0, rise=50.0, d=0.396, m=165.0, ea=500.0e6, rho=1000.0,
          g=9.807)
LL_W = (LL["m"] - LL["rho"] * math.pi * LL["d"] ** 2 / 4.0) * LL["g"]  # 410.295 N/m
LL_PUBLISHED = {"H": 11.40, "V_fair": 45.71, "V_anchor": 24.04}  # kN
LL_PUBLISHED_TOL = 0.2  # kN, MoorDyn's test criterion for the tabulated reactions


def ll_input(ei: float, segments: int = 68) -> str:
    """MoorDyn input of the Low and Langley line (MoorDyn v2.7.2 test data)."""
    return f"""MoorDyn input file: Low and Langley (2006) line, digitalmodel #5778
---------------------- LINE TYPES -------------------------------------------
TypeName   Diam     Mass/m     EA         BA/-zeta    EI         Cd     Ca     CdAx    CaAx
(name)     (m)      (kg/m)     (N)        (N-s/-)     (N-m^2)    (-)    (-)    (-)     (-)
main       {LL['d']}    {LL['m']}      {LL['ea']}    -0.5        {ei}    1.0    1.0    0.0     0.0
---------------------- POINTS -----------------------------------------------
ID    Type      X       Y       Z       Mass    Volume      CdA    Ca
(#)   (-)       (m)     (m)     (m)     (kg)    (m^3)       (m^2)  (-)
1     Fixed     -100    0       -55     0       0           0      0
2     Coupled   0       0       -5      0       0           0      0
---------------------- LINES ------------------------------------------------
ID   LineType   AttachA  AttachB  UnstrLen  NumSegs  LineOutputs
(#)   (name)     (#)      (#)       (m)       (-)     (-)
1      main      1        2         {LL['length']}       {segments}      -
---------------------- OPTIONS ----------------------------------------------
0             writeLog
0.001         dtM
3.0e6         kBot
3.0e5         cBot
100           WtrDpth
{LL['rho']}        WtrDnsty
{LL['g']}         g
midpoint5     tScheme
5.0           CdScaleIC
30            TmaxIC
1.0           dtIC
5e-3          threshIC
0             ICgenDynamic
------------------------- need this line ------------------------------------
"""


def _ll_system(ei: float, tmp: str):
    import moordyn

    path = Path(tmp) / "ll.txt"
    path.write_text(ll_input(ei), encoding="utf-8")
    system = moordyn.Create(str(path))
    moordyn.SetVerbosity(system, moordyn.LEVEL_ERR)
    return moordyn, system


def ll_moordyn_static(ei: float, hold_s: float = 20.0, n: int = 400):
    """Fairlead (H, V) in kN, mean over the second half of a fixed-fairlead hold."""
    with tempfile.TemporaryDirectory() as tmp, md._quiet_stdout():
        moordyn, system = _ll_system(ei, tmp)
        try:
            r0 = [0.0, 0.0, -5.0]
            assert moordyn.Init(system, r0, [0.0, 0.0, 0.0]) == 0
            t, fx, fz, count = 0.0, 0.0, 0.0, 0
            for k in range(n):
                f = moordyn.Step(system, r0, [0.0, 0.0, 0.0], t, hold_s / n)
                t += hold_s / n
                if k >= n // 2:
                    fx, fz, count = fx + f[0], fz + f[2], count + 1
        finally:
            moordyn.Close(system)
    return abs(fx / count) / 1e3, abs(fz / count) / 1e3


def ll_moordyn_motion(case: int, dt: float = 0.005):
    """Replays MoorDyn's case123 driver: 10 m, 27 s motion in x, y or z.

    Returns (t, published kN, MoorDyn kN) at the digitised reference times.
    """
    amp, period = 10.0, 27.0
    with (FIXTURE / f"case_{case}.csv").open(encoding="utf-8") as fh:
        ref = [(float(a), float(b)) for a, b in csv.reader(fh)]
    rows, i = [], 0
    with tempfile.TemporaryDirectory() as tmp, md._quiet_stdout():
        moordyn, system = _ll_system(120.8e3, tmp)
        try:
            line, point = moordyn.GetLine(system, 1), moordyn.GetPoint(system, 2)
            r0 = list(moordyn.GetPointPos(point))
            assert moordyn.Init(system, r0, [0.0, 0.0, 0.0]) == 0
            n_seg = moordyn.GetLineN(line)
            t, ramp = 0.0, period
            while t < 80.0 + ramp and i < len(ref):
                f = min(t / ramp, 1.0)
                f = f**3 * (6 * f * f - 15 * f + 10)
                r = list(moordyn.GetPointPos(point))
                x = r0[case - 1] + f * amp * math.sin(2 * math.pi / period * (t + dt))
                u = [0.0, 0.0, 0.0]
                u[case - 1] = (x - r[case - 1]) / dt
                moordyn.Step(system, r, u, t, dt)
                t += dt
                if t - ramp >= ref[i][0] - 1e-9:
                    force = moordyn.GetLineNodeForce(line, n_seg)
                    rows.append((t - ramp, ref[i][1], math.sqrt(sum(c * c for c in force)) / 1e3))
                    i += 1
        finally:
            moordyn.Close(system)
    assert i == len(ref)
    return rows


def test_low_langley_static_repository_against_published_and_hand():
    h, v = hand_catenary(LL["length"], LL["span"], LL["rise"], LL_W, LL["ea"], grounded=False)
    res = repo_catenary(LL["length"], LL["span"], LL["rise"], LL_W, LL["ea"])
    assert res.horizontal_tension == pytest.approx(h, rel=1e-9)
    assert res.vertical_tension_fairlead == pytest.approx(v, rel=1e-9)
    v_anchor = LL_W * LL["length"] - res.vertical_tension_fairlead
    # The repository omits bending stiffness: H is 0.072 kN (0.63 %) above the
    # published value, inside MoorDyn's 0.2 kN test criterion.
    assert res.horizontal_tension / 1e3 == pytest.approx(11.4723, abs=1e-4)
    assert res.horizontal_tension / 1e3 - LL_PUBLISHED["H"] == pytest.approx(0.072, abs=1e-3)
    assert abs(res.vertical_tension_fairlead / 1e3 - LL_PUBLISHED["V_fair"]) < LL_PUBLISHED_TOL
    assert abs(v_anchor / 1e3 - LL_PUBLISHED["V_anchor"]) < LL_PUBLISHED_TOL


def test_low_langley_static_moordyn_bending_explains_the_difference():
    pytest.importorskip("moordyn")
    res = repo_catenary(LL["length"], LL["span"], LL["rise"], LL_W, LL["ea"])
    h0, v0 = ll_moordyn_static(ei=0.0)
    assert h0 == pytest.approx(res.horizontal_tension / 1e3, rel=5e-4)
    assert v0 == pytest.approx(res.vertical_tension_fairlead / 1e3, rel=5e-4)
    h1, v1 = ll_moordyn_static(ei=120.8e3)
    assert abs(h1 - LL_PUBLISHED["H"]) < LL_PUBLISHED_TOL
    assert abs(v1 - LL_PUBLISHED["V_fair"]) < LL_PUBLISHED_TOL
    assert h1 < h0  # bending stiffness lowers the fairlead H


# Quasi-static comparator: repository catenary at the extreme fairlead offsets.
def ll_quasi_static_kn(case: int) -> tuple[float, float]:
    def t_fair(span, rise):
        return repo_catenary(LL["length"], span, rise, LL_W, LL["ea"]).total_tension_fairlead / 1e3

    if case == 1:
        values = (t_fair(110.0, 50.0), t_fair(90.0, 50.0))
    elif case == 2:
        values = (t_fair(math.hypot(100.0, 10.0), 50.0), t_fair(100.0, 50.0))
    else:
        values = (t_fair(100.0, 60.0), t_fair(100.0, 40.0))
    return max(values), min(values)


# (max |error| kN, published max, published min, quasi-static max, quasi-static min)
LL_DYNAMIC_RECORD = {
    1: (0.526, 52.24, 41.48, 48.165, 46.455),
    2: (0.331, 49.12, 44.29, 47.181, 47.140),
    3: (0.810, 57.78, 36.78, 49.377, 44.955),
}


def ll_reference(case: int) -> np.ndarray:
    """Digitised published curve: columns time after the ramp (s), tension (kN)."""
    with (FIXTURE / f"case_{int(case)}.csv").open(encoding="utf-8") as fh:
        return np.asarray([(float(a), float(b)) for a, b in csv.reader(fh)], dtype=float)


def check_dynamic_rows(rows, case: int, dt: float = 0.005) -> float:
    """Check a MoorDyn fairlead history against the published curve.

    Every time, reference and prediction must be finite before any extremum is
    taken (Python's ``max`` skips a NaN that follows a number), and, as in
    MoorDyn's own driver, the error is checked at every sample. Returns the
    largest absolute error, kN.
    """
    case = int(case)
    ref = ll_reference(case)
    try:
        arr = np.asarray(rows, dtype=float)
    except (TypeError, ValueError) as exc:
        raise AssertionError(f"rows are not a numeric (t, published, MoorDyn) table: {exc}")
    assert arr.shape == (len(ref), 3), f"expected {(len(ref), 3)}, got {arr.shape}"
    assert np.isfinite(arr).all(), "nonfinite time, reference or prediction"
    t, published, moordyn_kn = arr.T
    assert np.all(np.diff(t) > 0.0), "times not increasing"
    # Each sample is the first MoorDyn step at or after the digitised time.
    assert np.all(t - ref[:, 0] >= -1e-9) and np.all(t - ref[:, 0] < dt + 1e-9)
    assert np.array_equal(published, ref[:, 1])
    err = np.abs(moordyn_kn - published)
    assert np.all(err < 1.0), f"error above 1.0 kN at t = {t[err >= 1.0]}"  # MoorDyn's limit
    max_err, pub_max, pub_min, qs_max, qs_min = LL_DYNAMIC_RECORD[case]
    assert float(err.max()) == pytest.approx(max_err, abs=0.05)
    assert published.max() == pytest.approx(pub_max, abs=0.01)
    assert published.min() == pytest.approx(pub_min, abs=0.01)
    q_max, q_min = ll_quasi_static_kn(case)
    assert (q_max, q_min) == pytest.approx((qs_max, qs_min), abs=1e-3)
    # Dynamic amplification of the peak, and of the tension range, over the
    # quasi-static catenary at the extreme offsets.
    assert moordyn_kn.max() / q_max > 1.0
    assert (pub_max - pub_min) / (q_max - q_min) > 2.5
    return float(err.max())


@pytest.mark.parametrize("case", [1, 2, 3])
def test_low_langley_fairlead_oscillation(case):
    pytest.importorskip("moordyn")
    check_dynamic_rows(ll_moordyn_motion(case), case)


# --------------------------------------------------------------------------- checks of the checks
# These run without MoorDyn: they feed the two checks above with histories and
# shapes that must fail, and with a control that must pass.
def _mock_rows(case):
    """Prediction equal to the reference, except the first sample carries the recorded error."""
    ref = ll_reference(case)
    rows = [(t, p, p) for t, p in ref.tolist()]
    t, p, _ = rows[0]
    rows[0] = (t, p, p + LL_DYNAMIC_RECORD[int(case)][0])
    return rows


@pytest.mark.parametrize("case", [1, 2, np.int32(3)])
def test_dynamic_check_control_passes(case):
    assert check_dynamic_rows(_mock_rows(case), case) == pytest.approx(
        LL_DYNAMIC_RECORD[int(case)][0], abs=1e-9)


@pytest.mark.parametrize("case", [1, 2, 3])
@pytest.mark.parametrize("column", [0, 1, 2])
@pytest.mark.parametrize("bad", [math.nan, math.inf, None])
def test_dynamic_check_rejects_nonfinite_sample(case, column, bad):
    rows = _mock_rows(case)
    row = list(rows[1])
    row[column] = bad
    rows[1] = tuple(row)
    with pytest.raises(AssertionError):
        check_dynamic_rows(rows, case)


@pytest.mark.parametrize("case", [1, 2, 3])
def test_dynamic_check_rejects_missing_column_and_short_history(case):
    rows = _mock_rows(case)
    with pytest.raises(AssertionError):
        check_dynamic_rows([(t, p) for t, p, _ in rows], case)
    with pytest.raises(AssertionError):
        check_dynamic_rows(rows[:-1], case)
    with pytest.raises(AssertionError):
        check_dynamic_rows([rows[0][:2]] + rows[1:], case)  # ragged


def test_dynamic_check_rejects_single_sample_over_limit():
    rows = _mock_rows(1)
    t, p, _ = rows[100]
    rows[100] = (t, p, p + 1.0)
    with pytest.raises(AssertionError):
        check_dynamic_rows(rows, 1)


def _repo_line_result(name):
    c = LINES[name]
    w = submerged_weight(c)
    return c, repo_catenary(c["length"], c["span"], c["rise"], w, c["ea"], depth=c["rise"])


def _profile_nodes(c, res, segments):
    x = np.linspace(0.0, c["span"], int(segments) + 1)
    return np.column_stack([x, np.interp(x, res.shape_x, res.shape_y)]).tolist()


@pytest.mark.parametrize("name", sorted(LINES))
def test_shape_check_control_passes(name):
    c, res = _repo_line_result(name)
    nodes = _profile_nodes(c, res, 80)
    nodes[0], nodes[-1] = [0.0, 0.0], [c["span"], c["rise"]]
    assert check_static_shape(nodes, res, c, segments=np.int32(80)) < 1e-6


@pytest.mark.parametrize("name", sorted(LINES))
def test_shape_check_rejects_endpoints_only(name):
    c, res = _repo_line_result(name)
    with pytest.raises(AssertionError):
        check_static_shape([(0.0, 0.0), (c["span"], c["rise"])], res, c, segments=80)


@pytest.mark.parametrize("name", sorted(LINES))
def test_shape_check_rejects_bad_interior(name):
    c, res = _repo_line_result(name)
    good = _profile_nodes(c, res, 80)
    good[0], good[-1] = [0.0, 0.0], [c["span"], c["rise"]]
    chord = [[x, c["rise"] * x / c["span"]] for x, _ in good]  # straight line, no sag
    nan_node = [list(p) for p in good]
    nan_node[40][1] = math.nan
    reversed_ = [good[0]] + good[1:-1][::-1] + [good[-1]]
    for nodes in (chord, nan_node, reversed_, good[:-2] + good[-1:]):
        with pytest.raises(AssertionError):
            check_static_shape(nodes, res, c, segments=80)
