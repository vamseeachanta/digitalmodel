#!/usr/bin/env python3
"""pyHAMS matched cases: floating hemisphere and truncated cylinder (#5779, pilot P15).

Second step of the pyHAMS pilot (``pyhams_cylinder_pilot.py`` holds the
first). Each case gives pyHAMS 1.3.1 and, when installed, Capytaine 3.1.0
the same panels, density, gravity and frequencies, and judges both against
a closed-form value derived here, not against each other.

Cases
-----
1. Floating hemisphere, radius 1 m, centre at still water level, infinite
   depth. Heave and surge added mass at the zero- and infinite-frequency
   limits against :func:`hemisphere_limit`, a Legendre series for the
   rigid-lid (omega -> 0) and the phi = 0 (omega -> infinity) free-surface
   conditions. Hulme (1982, J. Fluid Mech. 121:443) treats the same body at
   finite frequency; its tables were not accessible to this pilot, so no
   value is quoted from it.
2. Hemisphere at finite frequency: heave and surge damping against the
   Haskind relation applied to the same solver's excitation force
   (:func:`haskind_damping`). This is a consistency check of each solver's
   radiation and diffraction solutions, not an independent reference.
3. Truncated cylinder, radius 1 m, draft 0.5 m, 10 m depth: heave added mass
   and damping against ``hydrodynamics.diffraction.analytical_cylinder``
   (eigenfunction solution), and surge damping against Haskind.

Hand calculation (cases 1 and 2)
--------------------------------
Spherical coordinates about the centre, mu = cos(theta) with theta from the
downward vertical. At the limits the free-surface condition is either
d(phi)/dz = 0 (omega -> 0) or phi = 0 (omega -> infinity). Reflecting the
wetted hemisphere in z = 0, the problem becomes a full sphere whose normal
velocity is the even (omega -> 0) or odd (omega -> infinity) extension of
the hemisphere's normal velocity: mu for heave, sqrt(1 - mu^2) cos(phi) for
surge. Expanding that velocity in normalised associated Legendre functions,
V = sum d_n Pbar_n^m(mu) cos(m phi), the exterior potential is
phi = -sum a d_n / (n + 1) (a / r)^(n + 1) Pbar_n^m cos(m phi), and

    A = -rho int_S phi d(phi)/dn dS = rho a^3 (c_m / 2) sum d_n^2 / (n + 1),

with c_0 = 2 pi, c_1 = pi and the half for the wetted half of the sphere.
Divided by rho V, V = 2/3 pi a^3, the series give exactly 0.5 for heave at
omega -> infinity and surge at omega -> 0 (a single dipole term), and
0.830951 for heave at omega -> 0 and 0.273240 for surge at omega -> infinity.

Haskind (energy) relation, per metre of wave amplitude, for a body
symmetric about the wave direction: B_jj = k / (8 pi rho g Cg) int |X_j|^2
d(beta). For an axisymmetric body |X_3| does not depend on the heading and
|X_1(beta)| = |X_1(0)| |cos beta|, so B_33 = k |X_3|^2 / (4 rho g Cg) and
B_11 = k |X_1|^2 / (8 rho g Cg).

Depth sign: ``pyhams.write_control_file`` writes ``-waterDepth`` and HAMS
reads a negative depth as infinite depth (``pyhams_cylinder_pilot.py``).
:func:`run_pyhams` takes ``depth=math.inf`` for infinite depth.

The pilot ran Capytaine in its own environment with numpy 2, apart from the
repository environment; that is the pilot's set-up, not a stated package
requirement::

    uv venv cpt && VIRTUAL_ENV=cpt uv pip install pyhams==1.3.1 capytaine==3.1.0 scipy
    cpt/bin/python scripts/oss_pilots/pyhams_matched_cases.py
"""

from __future__ import annotations

import argparse
import importlib.util
import math
import runpy
import sys
import tempfile
import time
from numbers import Integral, Real
from pathlib import Path

import numpy as np

_PILOT = Path(__file__).resolve().with_name("pyhams_cylinder_pilot.py")
_spec = importlib.util.spec_from_file_location("_pyhams_cylinder_pilot", _PILOT)
cyl = importlib.util.module_from_spec(_spec)
sys.modules.setdefault(_spec.name, cyl)
_spec.loader.exec_module(cyl)

RHO = 1000.0  # kg/m3
G = 9.81  # m/s2
RADIUS = 1.0  # m, hemisphere and cylinder
HEMISPHERE_OMEGAS = (0.99, 1.4, 1.98, 2.8)  # rad/s, ka = 0.1, 0.2, 0.4, 0.8
MAX_DEGREE = 4096  # About 256 MiB of stored polynomials at twice this quadrature order.
CYLINDER_DEPTH = 10.0  # m
CYLINDER_OMEGAS = (0.5, 1.0, 2.0)  # rad/s


def _real(name, value, *, allow_inf=False):
    if isinstance(value, Real) and not isinstance(value, bool):
        try:
            number = float(value)
            if math.isfinite(number) or (allow_inf and number == math.inf):
                return number
        except OverflowError:
            pass
    raise ValueError(f"{name} must be a finite real number" + (" or +inf" if allow_inf else ""))


def _positive(name, value, *, allow_inf=False):
    number = _real(name, value, allow_inf=allow_inf)
    if number <= 0:
        raise ValueError(f"{name} must be positive")
    return number


def _count(name, value, minimum=1, maximum=2**31 - 1):
    if (not isinstance(value, Integral) or isinstance(value, bool)
            or not minimum <= int(value) <= maximum):
        raise ValueError(f"{name} must be an integer in [{minimum}, {maximum}]")
    return int(value)


# --- closed-form references -------------------------------------------------

def _legendre_bar(m: int, nmax: int, x: np.ndarray) -> dict[int, np.ndarray]:
    """Pbar_n^m(x) for n = m..nmax, normalised so that int_{-1}^{1} Pbar^2 dx = 1."""
    m = _count("m", m, 0)
    nmax = _count("nmax", nmax, m, MAX_DEGREE)
    x = np.asarray(x)
    if (x.dtype.kind not in "iuf" or x.size == 0 or not np.all(np.isfinite(x))
            or np.any(x < -1) or np.any(x > 1)):
        raise ValueError("x must contain real points in [-1, 1]")
    x = x.astype(float, copy=False)
    s = np.sqrt(1.0 - x * x)
    p_mm = np.full_like(x, math.sqrt(0.5))
    for k in range(1, m + 1):  # Pbar_k^k from Pbar_{k-1}^{k-1}
        p_mm = -math.sqrt((2 * k + 1) / (2 * k)) * s * p_mm
    out = {m: p_mm}
    if nmax > m:
        out[m + 1] = math.sqrt(2 * m + 3) * x * p_mm
    for n in range(m + 2, nmax + 1):
        a = math.sqrt((4 * n * n - 1) / (n * n - m * m))
        b = math.sqrt(((n - 1) ** 2 - m * m) / (4 * (n - 1) ** 2 - 1))
        out[n] = a * (x * out[n - 1] - b * out[n - 2])
    return out


def _gauss_legendre(n: int) -> tuple[np.ndarray, np.ndarray]:
    """Gauss-Legendre nodes and weights on [-1, 1] by Newton iteration.

    Same result as ``numpy.polynomial.legendre.leggauss`` but without its
    dense eigenvalue solve, which takes tens of seconds at n = 1600 when BLAS
    threads compete with parallel test workers.
    """
    n = _count("n", n, 1, 2 * MAX_DEGREE)
    i = np.arange(1, n + 1)
    x = np.cos(math.pi * (i - 0.25) / (n + 0.5))
    for _ in range(100):
        p0, p1 = np.ones_like(x), x.copy()
        for k in range(2, n + 1):
            p0, p1 = p1, ((2 * k - 1) * x * p1 - (k - 1) * p0) / k
        dp = n * (x * p1 - p0) / (x * x - 1)
        dx = p1 / dp
        x = x - dx
        if np.max(np.abs(dx)) < 1e-15:
            break
    p0, p1 = np.ones_like(x), x.copy()
    for k in range(2, n + 1):
        p0, p1 = p1, ((2 * k - 1) * x * p1 - (k - 1) * p0) / k
    dp = n * (x * p1 - p0) / (x * x - 1)
    w = 2 / ((1 - x * x) * dp * dp)
    return x[::-1], w[::-1]


def _series(mode: str, limit: str, nmax: int) -> float:
    if mode not in ("heave", "surge"):
        raise ValueError("mode must be heave or surge")
    if limit not in ("zero", "infinite"):
        raise ValueError("limit must be zero or infinite")
    m = {"heave": 0, "surge": 1}[mode]
    nmax = _count("nmax", nmax, m, MAX_DEGREE)
    odd = {"zero": 0, "infinite": 1}[limit]  # parity of n - m kept
    x, w = _gauss_legendre(max(2 * nmax, 200))
    x, w = (x + 1) / 2, w / 2  # [0, 1]; the extension sets the other half
    velocity = x if m == 0 else np.sqrt(1 - x * x)
    total = 0.0
    for n, p in _legendre_bar(m, nmax, x).items():
        if (n - m) % 2 == odd:
            d = 2 * float(np.sum(w * velocity * p))
            total += d * d / (n + 1)
    c_m = 2 * math.pi if m == 0 else math.pi
    return (c_m / 2) * total / (2 / 3 * math.pi)


def hemisphere_limit(mode: str, limit: str, nmax: int = 400) -> float:
    """Added mass of a floating hemisphere / (rho 2/3 pi a^3) at omega -> 0 or infinity.

    ``mode`` is ``"heave"`` or ``"surge"``; ``limit`` is ``"zero"`` or
    ``"infinite"``. The series terms fall as n^-3 for surge at infinity, so
    the sum is extrapolated from ``nmax`` and ``nmax / 2`` (Richardson, error
    proportional to n^-2). Both truncations must include degree two.
    The pilot caps nmax at 4096 (about 256 MiB of stored polynomials).
    """
    nmax = _count("nmax", nmax, 4, MAX_DEGREE)
    fine, coarse = _series(mode, limit, nmax), _series(mode, limit, nmax // 2)
    return fine + (fine - coarse) / 3


def deep_or_finite_k(omega: float, depth: float) -> float:
    """Wave number from omega^2 = g k tanh(k h) for finite positive omega and depth.

    h = inf gives omega^2 / g. Deep finite water (kh in the hundreds or more)
    converges to the same value.
    """
    omega = _positive("omega", omega)
    depth = _positive("depth", depth, allow_inf=True)
    k0 = _positive("omega squared / g", omega / G * omega)
    if k0 * depth >= 20:  # tanh(20) rounds to 1 in double precision
        return k0
    # Start at the shallow-water asymptote to avoid a near-zero derivative.
    k = max(k0, omega / math.sqrt(G) / math.sqrt(depth))
    for _ in range(100):
        kh = k * depth
        t = math.tanh(kh)
        step = (k * t - k0) / (t + kh * (1 - t * t))
        k -= step
        if abs(step) <= 1e-14 * k:
            return k
    raise ValueError("wave number did not converge for omega and depth")


def haskind_damping(omega: float, x_abs: float, mode: str, depth: float) -> float:
    """Damping (N s/m) of an axisymmetric body from its excitation (N per m amplitude)."""
    if mode not in ("heave", "surge"):
        raise ValueError("mode must be heave or surge")
    x_abs = _real("x_abs", x_abs)
    if x_abs < 0:
        raise ValueError("x_abs must be nonnegative")
    k = deep_or_finite_k(omega, depth)
    omega, depth = float(omega), float(depth)
    kh = math.inf if math.isinf(depth) else k * depth
    cg = (omega / 2) / k * (1.0 if kh > 350 else 1 + 2 * kh / math.sinh(2 * kh))
    share = {"heave": 4.0, "surge": 8.0}[mode]
    return _real("damping from omega and x_abs", k * x_abs * x_abs / (share * RHO * G * cg))


# --- mesh ---------------------------------------------------------------------

def _mesh_counts(mesh, *names):
    if not isinstance(mesh, (tuple, list, np.ndarray)) or np.ndim(mesh) != 1 or len(mesh) != len(names):
        raise ValueError(f"mesh requires {len(names)} counts")
    counts = tuple(_count(name, value, 3 if i == 0 else 1)
                   for i, (name, value) in enumerate(zip(names, mesh)))
    # The shared HullMesh.pnl writer uses five columns for node identifiers.
    if counts[0] * sum(counts[1:]) + 1 > 99999:
        raise ValueError("mesh exceeds the five-digit node field")
    return counts


def hemisphere_panels(radius: float, n_theta: int = 32, n_phi: int = 8):
    """Wetted hemisphere, centre at still water level, 1-based node ids.

    Rings from the waterline (polar angle 0) down to the pole; quadrilaterals
    between rings and triangles at the pole. The vertex order matches
    ``cylinder_panels``, so the right-hand normal points into the water.
    """
    radius = _positive("radius", radius)
    n_theta, n_phi = _mesh_counts((n_theta, n_phi), "n_theta", "n_phi")
    nodes: list[tuple[float, float, float]] = []
    theta = [2 * math.pi * i / n_theta for i in range(n_theta)]
    rings = []
    for j in range(n_phi):
        alpha = 0.5 * math.pi * j / n_phi
        rho_, z = radius * math.cos(alpha), -radius * math.sin(alpha)
        start = len(nodes)
        nodes += [(rho_ * math.cos(t), rho_ * math.sin(t), z) for t in theta]
        rings.append([start + i + 1 for i in range(n_theta)])
    nodes.append((0.0, 0.0, -radius))
    pole = len(nodes)
    panels: list[tuple[int, ...]] = []
    for j in range(n_phi - 1):
        for i in range(n_theta):
            k = (i + 1) % n_theta
            panels.append((rings[j][i], rings[j + 1][i], rings[j + 1][k], rings[j][k]))
    for i in range(n_theta):
        panels.append((rings[-1][i], pole, rings[-1][(i + 1) % n_theta]))
    return nodes, panels


# --- solvers ------------------------------------------------------------------

def _frequencies(omegas):
    if not isinstance(omegas, (list, tuple, np.ndarray)) or np.ndim(omegas) != 1 or not len(omegas):
        raise ValueError("omegas must be a nonempty sequence")
    values = [_positive("omegas", om) for om in omegas]
    for omega in values:
        _positive("omegas squared", omega * omega)
    if len(set(values)) != len(values):
        raise ValueError("omegas must be distinct")
    return values


def _solver_inputs(nodes, panels, depth, omegas, limits):
    depth = _positive("depth", depth, allow_inf=True)
    omegas = _frequencies(omegas)
    if not isinstance(limits, bool):
        raise ValueError("limits must be boolean")
    xyz = np.asarray(nodes, dtype=object)
    if xyz.ndim != 2 or xyz.shape[1] != 3 or not len(xyz):
        raise ValueError("nodes must be finite coordinate triples")
    for coordinate in xyz.flat:
        _real("nodes", coordinate)
    if depth <= -float(xyz[:, 2].min()):
        raise ValueError("depth must exceed the draft")
    if not isinstance(panels, (tuple, list, np.ndarray)) or not len(panels):
        raise ValueError("panels must be a nonempty sequence")
    for face in panels:
        if (not isinstance(face, (tuple, list, np.ndarray)) or len(face) not in (3, 4)
                or len(set(face)) != len(face)
                or any(not isinstance(v, Integral) or isinstance(v, bool) or not 1 <= v <= len(nodes)
                       for v in face)):
            raise ValueError("panels need three or four distinct node IDs")
    return depth, omegas


def run_pyhams(nodes, panels, depth: float, omegas, limits: bool = False, threads: int = 4) -> dict:
    """Heave and surge coefficients in SI units; ``depth=math.inf`` for deep water.

    With ``limits`` the zero- and infinite-frequency added masses are added as
    ``A33_0``, ``A33_inf``, ``A11_0`` and ``A11_inf`` (kg).
    Raises ImportError when pyHAMS is absent.
    """
    depth, omegas = _solver_inputs(nodes, panels, depth, omegas, limits)
    # pyHAMS 1.3.1 appends D0 to the depth. A second exponent aborts Fortran.
    if "e" in str(depth):
        raise ValueError("depth cannot use exponent notation in the HAMS control file")
    threads = _count("threads", threads)
    from pyhams import pyhams as ph

    # pyhams negates the argument; HAMS reads a negative depth as infinite.
    hams_depth = 1000.0 if math.isinf(depth) else -depth
    with tempfile.TemporaryDirectory() as tmp:
        ph.create_hams_dirs(tmp)
        cyl.write_pnl(Path(tmp) / "Input" / "HullMesh.pnl", nodes, panels)
        ph.write_hydrostatic_file(tmp)
        ph.write_control_file(tmp, waterDepth=hams_depth, incFLim=int(limits), iFType=3,
                              oFType=3, numFreqs=len(omegas), freqList=list(omegas),
                              numHeadings=1, headingList=[0.0], refBodyLen=1.0,
                              numThreads=threads)
        start = time.perf_counter()
        with cyl._chdir(Path(tmp)):
            ph.run_hams(tmp)
        seconds = time.perf_counter() - start
        out_dir = Path(tmp) / "Output" / "Wamit_format"
        raw1 = np.loadtxt(out_dir / "Buoy.1", usecols=(0, 1, 2, 3))
        added, damping, w = ph.read_wamit1(str(out_dir / "Buoy.1"))
        x_mod, _, _, _, w3, headings = ph.read_wamit3(str(out_dir / "Buoy.3"))
    w = np.asarray(w)
    finite = w > 0
    if (len(w[finite]) != len(omegas) or len(w3) != len(omegas)
            or not np.allclose(w[finite], sorted(omegas)) or not np.allclose(w3, sorted(omegas))):
        raise RuntimeError(f"HAMS frequencies {w} differ from the request {sorted(omegas)}")
    if not (len(headings) == 1 and abs(float(headings[0])) < 1e-9):
        raise RuntimeError(f"HAMS excitation headings {list(headings)} are not heading 0")
    scale = RHO  # reference length 1 m
    out = {
        "omegas": [float(v) for v in w[finite]],
        "A33_kg": [float(v) * scale for v in added[2, 2][finite]],
        "B33_Ns_m": [float(v) * scale * om for v, om in zip(damping[2, 2][finite], w[finite])],
        "A11_kg": [float(v) * scale for v in added[0, 0][finite]],
        "B11_Ns_m": [float(v) * scale * om for v, om in zip(damping[0, 0][finite], w[finite])],
        "X3_N_m": [float(v) * RHO * G for v in x_mod[0, 2]],
        "X1_N_m": [float(v) * RHO * G for v in x_mod[0, 0]],
        "panels": len(panels), "seconds": seconds, "pyhams_version": cyl._version(),
    }
    if limits:
        # With oFType=3 column 1 is the frequency: 0 marks omega = 0 and -1 marks
        # omega = infinity (checked on the hemisphere against the series limits).
        for tag, mark in (("0", 0.0), ("inf", -1.0)):
            for key, i in (("A33", 3), ("A11", 1)):
                row = raw1[(raw1[:, 0] == mark) & (raw1[:, 1] == i) & (raw1[:, 2] == i)]
                if row.shape[0] != 1:
                    raise RuntimeError(f"HAMS wrote no {key} limit at period mark {mark}")
                out[f"{key}_{tag}"] = float(row[0, 3]) * scale
    return out


def run_capytaine(nodes, panels, depth: float, omegas, limits: bool = False,
                  method: str = "indirect") -> dict:
    """Same panels and keys as :func:`run_pyhams`, solved by Capytaine.

    ``method`` is Capytaine's boundary integral formulation: ``"indirect"``
    (source distribution, the Capytaine default and the only one that
    ``hydrodynamics.capytaine.solver`` admits) or ``"direct"`` (Green's second
    identity, the formulation HAMS uses). Raises ImportError when Capytaine
    is absent.
    """
    depth, omegas = _solver_inputs(nodes, panels, depth, omegas, limits)
    if method not in ("indirect", "direct"):
        raise ValueError("method must be indirect or direct")
    import capytaine as cpt
    from capytaine.bem.airy_waves import froude_krylov_force

    faces = [[v - 1 for v in p] + [p[-1] - 1] * (4 - len(p)) for p in panels]
    body = cpt.FloatingBody(mesh=cpt.Mesh(vertices=np.array(nodes), faces=np.array(faces)),
                            dofs=cpt.rigid_body_dofs(rotation_center=(0.0, 0.0, 0.0)))
    solver = cpt.BEMSolver(method=method)
    env = dict(water_depth=depth, rho=RHO, g=G)
    keys = ("A33_kg", "B33_Ns_m", "A11_kg", "B11_Ns_m", "X3_N_m", "X1_N_m")
    out: dict = {k: [] for k in keys}
    start = time.perf_counter()
    for om in sorted(omegas):
        for dof, a, b in (("Heave", "A33_kg", "B33_Ns_m"), ("Surge", "A11_kg", "B11_Ns_m")):
            r = solver.solve(cpt.RadiationProblem(body=body, radiating_dof=dof, omega=om, **env))
            out[a].append(float(r.added_masses[dof]))
            out[b].append(float(r.radiation_dampings[dof]))
        problem = cpt.DiffractionProblem(body=body, wave_direction=0.0, omega=om, **env)
        d, fk = solver.solve(problem).forces, froude_krylov_force(problem)
        out["X3_N_m"].append(float(abs(d["Heave"] + fk["Heave"])))
        out["X1_N_m"].append(float(abs(d["Surge"] + fk["Surge"])))
    if limits:
        for tag, om in (("0", 0.0), ("inf", math.inf)):
            for dof, key in (("Heave", "A33"), ("Surge", "A11")):
                r = solver.solve(cpt.RadiationProblem(body=body, radiating_dof=dof, omega=om, **env))
                out[f"{key}_{tag}"] = float(r.added_masses[dof])
    out.update(omegas=sorted(omegas), panels=len(panels), seconds=time.perf_counter() - start,
               capytaine_version=cyl._version("capytaine"), method=method)
    return out


# --- matched cases ------------------------------------------------------------

LIMIT_KEYS = {"A33_0": ("heave", "zero"), "A33_inf": ("heave", "infinite"),
              "A11_0": ("surge", "zero"), "A11_inf": ("surge", "infinite")}


def hemisphere_reference(radius: float = RADIUS) -> dict[str, float]:
    """Closed-form limit added masses (kg) of the floating hemisphere."""
    radius = _positive("radius", radius)
    mass = _positive("mass from radius", RHO * 2 / 3 * math.pi * radius * radius * radius)
    return {key: hemisphere_limit(*args) * mass for key, args in LIMIT_KEYS.items()}


def haskind_errors(result: dict, depth: float) -> dict[str, list[float]]:
    """``B / B_Haskind - 1`` for heave and surge at each frequency."""
    if not isinstance(result, dict):
        raise ValueError("result must contain frequencies and coefficients")
    omegas = _frequencies(result.get("omegas"))
    out = {}
    for b_key, x_key, mode in (("B33_Ns_m", "X3_N_m", "heave"), ("B11_Ns_m", "X1_N_m", "surge")):
        for key in (b_key, x_key):
            if np.shape(result.get(key)) != (len(omegas),):
                raise ValueError(f"{key} requires one value per frequency")
        out[b_key] = []
        for om, b, x in zip(omegas, result[b_key], result[x_key]):
            expected = haskind_damping(om, _positive(x_key, x), mode, depth)
            b = _real(b_key, b)
            if b < 0:
                raise ValueError(f"{b_key} must be nonnegative")
            error = b / _positive(x_key, expected) - 1
            out[b_key].append(_real(b_key, error))
    return out


def _solve(solver: str, nodes, panels, depth: float, omegas, limits: bool = False) -> dict:
    """``solver`` is ``pyhams``, ``capytaine`` (indirect) or ``capytaine-direct``."""
    if solver == "pyhams":
        return run_pyhams(nodes, panels, depth, omegas, limits)
    if solver in ("capytaine", "capytaine-direct"):
        method = "direct" if solver.endswith("direct") else "indirect"
        return run_capytaine(nodes, panels, depth, omegas, limits, method)
    raise ValueError(f"unknown solver {solver!r}")


def hemisphere_case(solver: str = "pyhams", mesh=(32, 8), omegas=HEMISPHERE_OMEGAS) -> dict:
    """Hemisphere limits against the series and finite-frequency damping against Haskind."""
    mesh = _mesh_counts(mesh, "n_theta", "n_phi")
    nodes, panels = hemisphere_panels(RADIUS, *mesh)
    result = _solve(solver, nodes, panels, math.inf, omegas, limits=True)
    ref = hemisphere_reference()
    return {"solver": solver, "mesh": mesh, "result": result, "reference": ref,
            "limit_rel": {k: result[k] / ref[k] - 1 for k in ref},
            "haskind_rel": haskind_errors(result, math.inf)}


def cylinder_case(solver: str = "pyhams", mesh=(32, 6, 6), omegas=CYLINDER_OMEGAS,
                  depth: float = CYLINDER_DEPTH) -> dict:
    """Truncated cylinder heave against the eigenfunction solution; damping against Haskind."""
    depth = _positive("depth", depth)
    if depth <= cyl.DRAFT:
        raise ValueError("depth must exceed the cylinder draft")
    mesh = _mesh_counts(mesh, "n_theta", "n_z", "n_r")
    nodes, panels = cyl.cylinder_panels(cyl.RADIUS, cyl.DRAFT, *mesh)
    result = _solve(solver, nodes, panels, depth, omegas)
    # Load just the NumPy/SciPy reference in the separate solver environment.
    path = _PILOT.parents[2] / "src/digitalmodel/hydrodynamics/diffraction/analytical_cylinder.py"
    analytical = runpy.run_path(str(path))
    geometry = analytical["CylinderGeometry"](cyl.RADIUS, cyl.DRAFT, depth)
    # Table 3 uses a fixed 60-mode reference at the published depth.
    modes = 60 if depth == CYLINDER_DEPTH else None
    rows = [analytical["heave_added_mass_damping"](om, geometry, water_density=RHO, modes=modes)
            for om in sorted(omegas)]
    ref = {"omegas": sorted(omegas), "A33_kg": [r.added_mass for r in rows],
           "B33_Ns_m": [r.damping for r in rows]}
    n = len(omegas)
    return {"solver": solver, "mesh": mesh, "result": result, "reference": ref,
            "A33_rel": cyl.relative_differences(result["A33_kg"], ref["A33_kg"], n, "A33_kg"),
            "B33_rel": cyl.relative_differences(result["B33_Ns_m"], ref["B33_Ns_m"], n, "B33_Ns_m"),
            "haskind_rel": haskind_errors(result, depth)}


def _available(name: str) -> bool:
    return importlib.util.find_spec(name) is not None


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--meshes", type=int, nargs="+", default=(16, 32, 64),
                        help="hemisphere azimuth counts; polar rings are a quarter of each")
    args = parser.parse_args(argv)
    for n in args.meshes:
        _mesh_counts((n, n // 4), "n_theta", "n_phi")
    solvers = [s for s in ("pyhams", "capytaine", "capytaine-direct")
               if _available(s.split("-")[0])]
    ref = hemisphere_reference()
    print("Hemisphere limits, reference / (rho V):",
          {k: round(v / (RHO * 2 / 3 * math.pi), 6) for k, v in ref.items()})
    for solver in solvers:
        for n in args.meshes:
            out = hemisphere_case(solver, (n, n // 4))
            r = out["result"]
            print(f"\n{solver} hemisphere {r['panels']} panels, {r['seconds']:.1f} s")
            for k in LIMIT_KEYS:
                print(f"  {k}: {r[k] / (RHO * 2 / 3 * math.pi):.4f} rho V "
                      f"({100 * out['limit_rel'][k]:+.2f} %)")
            for i, om in enumerate(r["omegas"]):
                print(f"  omega {om:.2f}: A33 {r['A33_kg'][i]:.1f} B33 {r['B33_Ns_m'][i]:.1f} "
                      f"A11 {r['A11_kg'][i]:.1f} B11 {r['B11_Ns_m'][i]:.1f} "
                      f"X3 {r['X3_N_m'][i]:.1f} X1 {r['X1_N_m'][i]:.1f} | Haskind B33 "
                      f"{100 * out['haskind_rel']['B33_Ns_m'][i]:+.2f} % B11 "
                      f"{100 * out['haskind_rel']['B11_Ns_m'][i]:+.2f} %")
        out = cylinder_case(solver)
        r = out["result"]
        print(f"\n{solver} cylinder {r['panels']} panels, depth {CYLINDER_DEPTH} m, "
              f"{r['seconds']:.1f} s")
        for i, om in enumerate(r["omegas"]):
            print(f"  omega {om:.2f}: A33 {r['A33_kg'][i]:.1f} ({100 * out['A33_rel'][i]:+.2f} %) "
                  f"B33 {r['B33_Ns_m'][i]:.1f} ({100 * out['B33_rel'][i]:+.2f} %) "
                  f"A11 {r['A11_kg'][i]:.1f} B11 {r['B11_Ns_m'][i]:.2f} | Haskind B33 "
                  f"{100 * out['haskind_rel']['B33_Ns_m'][i]:+.2f} % B11 "
                  f"{100 * out['haskind_rel']['B11_Ns_m'][i]:+.2f} %")
    return 0


if __name__ == "__main__":
    sys.exit(main())
