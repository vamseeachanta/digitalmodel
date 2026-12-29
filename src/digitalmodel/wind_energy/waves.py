"""Wave layer: linear wave kinematics and Morison load on a vertical cylinder.

The dispersion relation is solved by the shared solver in
:func:`digitalmodel.subsea.pipeline.free_span.wave_velocity.solve_dispersion`.

Linear (Airy) theory. By default the load is integrated from the seabed to the
instantaneous surface with Wheeler stretching. Steep waves in shallow water lie
outside linear theory (stream function or cnoidal range); the Ursell number is
returned so the caller can flag this. Morison's equation per unit length:
dF = 0.5 rho Cd D |u| u + rho Cm (pi D^2 / 4) du/dt.

References
----------
* Morison, O'Brien, Johnson and Schaaf (1950), J. Petroleum Technology 2(5).
* DNV-RP-C205, sections 3 (wave kinematics) and 6 (Morison loads).
* Maximum wave height Hmax = 1.86 Hs for about 1,000 waves: DNV-RP-C205 (2010)
  section 3.5.11.5 (Arany et al. 2017, Eq. 74, gives about 1.87 Hs).
* Wheeler stretching of linear kinematics to the instantaneous surface.
"""

from __future__ import annotations

import numpy as np
from digitalmodel.common import validate as _v

from digitalmodel.subsea.pipeline.free_span.wave_velocity import solve_dispersion

G = 9.80665
RHO_SEAWATER = 1025.0
HMAX_OVER_HS = 1.86
BREAKING_RATIO = 0.78  # depth limited breaking, H / h (McCowan)


def wave_number(period_s: float, depth_m: float) -> float:
    """Finite depth wave number k, 1/m.

    Linear dispersion ``omega^2 = g k tanh(k d)`` solved by Newton iteration in
    ``free_span.wave_velocity.solve_dispersion`` with g = 9.80665 m/s2.
    A boolean period or depth, or a boolean array or column, raises ValueError
    (#6393). The period is a finite real scalar above zero
    (``validate.positive``): NaN, None, complex, text, a time value or an array
    is refused, so a complex period no longer drops its imaginary part.
    """
    for name, value in (("period_s", period_s), ("depth_m", depth_m)):
        if _holds_boolean(value):
            raise ValueError(f"{name} must be a number, not a boolean, got {value!r}")
    omega = 2.0 * np.pi / _v.positive("period_s", period_s)
    return float(solve_dispersion(np.array([omega]), depth_m)[0])


def _holds_boolean(value: object) -> bool:
    """True for a bool, a NumPy bool, a boolean array or column, or an array holding one.

    ``float()`` and NumPy arithmetic read ``np.array(True)``, ``np.array([True])``
    (a bool table column through ``.to_numpy()``) and an object array holding a
    bool as 1, so an ``isinstance`` test alone misses them (#6608 read).
    """
    if isinstance(value, (bool, np.bool_)):
        return True
    if hasattr(value, "to_numpy") and not isinstance(value, np.ndarray):
        # A categorical column reports kind "O" but is not object, and a
        # DataFrame has no single dtype; both hide a bool (#7354 read).
        value = value.to_numpy()
    dtype = getattr(value, "dtype", None)
    if getattr(dtype, "kind", None) == "b":
        return True
    if dtype is None and not isinstance(value, (list, tuple)):
        return False
    if dtype is not None and dtype != object:
        return False
    try:
        cells = np.asarray(value, dtype=object).ravel()
    except (TypeError, ValueError):
        return False
    return any(_holds_boolean(cell) for cell in cells)


def kinematics(height_m: float, period_s: float, depth_m: float, z, phase):
    """Horizontal particle velocity and acceleration (m/s, m/s2).

    ``z`` is measured upward from still water level (seabed at -depth).
    ``phase`` is k x - omega t; the crest passes at phase 0.

    The depth shape cosh(k(z + d)) / sinh(k d) is evaluated as
    exp(k z) (1 + exp(-2 k (z + d))) / (1 - exp(-2 k d)), which is the same
    value but does not overflow when k d exceeds about 710 (cosh and sinh
    leave the float range there). ``expm1`` keeps the denominator exact at
    small k d. Valid for z from -d up to the surface.
    """
    k = wave_number(period_s, depth_m)
    omega = 2.0 * np.pi / period_s
    height_m = _number("height_m", height_m, _v.non_negative)
    z = _v.finite_values("z", z)
    phase = _v.finite_values("phase", phase)
    if np.any(z < -depth_m) or np.any(z > 0):
        raise ValueError("z must be between the seabed and still water level")
    shape = np.exp(k * z) * (1.0 + np.exp(-2.0 * k * (z + depth_m))) / -np.expm1(-2.0 * k * depth_m)
    u = omega * height_m / 2.0 * shape * np.cos(phase)
    a = omega**2 * height_m / 2.0 * shape * np.sin(phase)
    return u, a


def design_wave(hs_m: float, depth_m: float) -> tuple[float, bool]:
    """Maximum wave height 1.86 Hs, capped at the breaking limit 0.78 h.

    Returns the height and whether the cap governed.
    """
    _v.positive("hs_m", hs_m)
    _v.positive("depth_m", depth_m)
    h = HMAX_OVER_HS * hs_m
    cap = BREAKING_RATIO * depth_m
    return (min(h, cap), h > cap)


def morison_pile_load(height_m: float, period_s: float, depth_m: float, diameter_m: float,
                      cd: float = 1.0, cm: float = 2.0, rho: float = RHO_SEAWATER,
                      n_z: int = 16, n_phase: int = 144, stretching: str = "wheeler") -> dict:
    """Peak base shear (kN) and peak mudline overturning moment (kN m) over one wave.

    Integrates Morison's equation from the seabed to the surface at a minimum of
    144 phases, rounding ``n_phase`` up to a multiple of four. Shear and moment can peak at different phases. Each is
    the largest absolute value over the cycle at its own phase. Use
    ``shear_phase_deg`` for the shear and ``phase_deg`` for the moment.
    ``stretching='wheeler'`` integrates to the instantaneous surface
    eta = H/2 cos(phase), evaluating the kinematics at
    z' = h (z - eta) / (h + eta); ``'none'`` stops at still water level.
    The depth integral uses ``n_z`` Gauss-Legendre points on
    each panel of :func:`_depth_nodes`, which follow the exp(k z) decay of the
    kinematics. It matches the Airy closed forms to a relative 1e-6 or better
    for kd from 0.02 to 1006 (issue #6375); the kinematics do not overflow
    above kd 710.

    Accepted inputs: finite real scalars (Python or NumPy), with H, T, d, D and
    ``rho`` above zero, ``cd`` and ``cm`` at or above zero, and ``n_z`` and
    ``n_phase`` whole numbers of at least 2. ``stretching`` is ``'wheeler'``
    or ``'none'``. Booleans, None, text and NaN raise ``ValueError``. H at or
    above 2 d is refused: the wave trough would reach the seabed and the
    Wheeler map divides by d + eta = 0. Waves above the depth-limited breaking
    height 0.78 d are computed but flagged with ``exceeds_breaking_limit``;
    linear theory does not describe them. A grid too large to index, an
    unresolved dispersion relation or numeric overflow raises ``ValueError``.
    """
    height_m = _number("height_m", height_m, _v.positive)
    period_s = _number("period_s", period_s, _v.positive)
    depth_m = _number("depth_m", depth_m, _v.positive)
    diameter_m = _number("diameter_m", diameter_m, _v.positive)
    cd = _number("cd", cd, _v.non_negative)
    cm = _number("cm", cm, _v.non_negative)
    rho = _number("rho", rho, _v.positive)
    n_z = _count("n_z", n_z)
    n_phase = _count("n_phase", n_phase)
    if not isinstance(stretching, str) or stretching not in ("wheeler", "none"):
        raise ValueError(f"stretching must be 'wheeler' or 'none', got {stretching!r}")
    if height_m >= 2.0 * depth_m:
        raise ValueError(f"height_m must be below 2 * depth_m = {2.0 * depth_m}, got {height_m}")
    breaking_height = BREAKING_RATIO * depth_m
    try:
        with np.errstate(over="raise", invalid="raise", divide="raise"):
            k = wave_number(period_s, depth_m)
            # The shared Newton solver floors k. Check that it solved this wave.
            if not np.isclose(G * k * np.tanh(k * depth_m), (2 * np.pi / period_s)**2,
                              rtol=1e-8, atol=0.0):
                raise ValueError("period_s and depth_m give unresolved wave dispersion")
            wavelength = 2 * np.pi / k
            ursell = height_m * wavelength**2 / depth_m**3
    except (ArithmeticError, ValueError) as exc:
        raise ValueError("Cannot resolve a wave for period_s and depth_m") from exc
    try:
        area = np.pi * diameter_m**2 / 4.0
    except OverflowError as exc:
        raise ValueError("diameter_m is too large for the pile area") from exc
    # Resolve mixed drag and inertia and include both quadrature phases.
    n_phase = max(144, 4 * ((n_phase + 3) // 4))
    ph = np.linspace(0.0, 2.0 * np.pi, n_phase, endpoint=False)
    # one row per phase; the Wheeler map z = -d + (z' + d) (d + eta) / d is linear,
    # so the integral over z is the integral over z' in [-d, 0] times (d + eta) / d.
    eta = height_m / 2.0 * np.cos(ph) if stretching == "wheeler" else np.zeros(n_phase)
    jac = (depth_m + eta) / depth_m
    zk, w = _depth_nodes(k, depth_m, n_z)
    z = -depth_m + (zk + depth_m) * jac[:, None]
    # Finite inputs can overflow even before NumPy sees the scalar products.
    # Check the peaks explicitly, including infinities propagated without a warning.
    with np.errstate(over="ignore", invalid="ignore"):
        u, a = kinematics(height_m, period_s, depth_m, zk[None, :], -ph[:, None])
        f = 0.5 * rho * cd * diameter_m * np.abs(u) * u + rho * cm * area * a  # N/m
        shear = (f * w).sum(axis=1) * jac
        moment = (f * (z + depth_m) * w).sum(axis=1) * jac
        inertia_only = rho * cm * area * G * height_m / 2.0 * np.tanh(k * depth_m)
    if not (np.isfinite(shear).all() and np.isfinite(moment).all()
            and np.isfinite(inertia_only) and np.isfinite(ursell)):
        raise ValueError("Nonfinite wave load for height_m, period_s, depth_m, diameter_m, rho, cd or cm")
    i = int(np.argmax(np.abs(moment)))
    j = int(np.argmax(np.abs(shear)))
    return {
        "base_shear_kn": float(abs(shear[j]) / 1000.0),
        "shear_phase_deg": float(np.degrees(ph[j])),
        "mudline_moment_knm": float(abs(moment[i]) / 1000.0),
        "phase_deg": float(np.degrees(ph[i])),
        "inertia_amplitude_kn": float(inertia_only / 1000.0),
        "wave_height_m": height_m,
        "period_s": period_s,
        "wavelength_m": float(wavelength),
        "ursell_number": float(ursell),
        "stretching": stretching,
        "breaking_height_m": float(breaking_height),
        "exceeds_breaking_limit": bool(height_m > breaking_height),
    }


def _depth_nodes(k: float, depth_m: float, n: int) -> tuple[np.ndarray, np.ndarray]:
    """Composite Gauss-Legendre nodes and weights on z' in [-d, 0].

    Linear kinematics decay as exp(k z') below the surface, so the panels start
    at the surface and double in width downward: 1/k, 1/k, 2/k, 4/k, ... until
    the seabed. Each panel carries ``n`` points. In shallow water (kd <= 1) this
    is a single panel over the full depth. ``k`` must be finite and above zero.
    """
    if not (k > 0.0 and np.isfinite(k)):
        raise ValueError(f"wave number k must be finite and above zero, got {k!r}")
    edges = [0.0]
    width = 1.0 / k
    while edges[-1] < depth_m:
        edges.append(min(depth_m, edges[-1] + width))
        width = edges[-1]
    x, wx = np.polynomial.legendre.leggauss(n)
    top = -np.asarray(edges[:-1])
    half = (np.asarray(edges[1:]) - np.asarray(edges[:-1])) / 2.0
    nodes = (top - half)[:, None] + half[:, None] * x[None, :]
    return nodes.ravel(), (half[:, None] * wx[None, :]).ravel()


def _number(name: str, value, check) -> float:
    """Apply a ``common.validate`` check, raising ``ValueError`` for every refusal."""
    try:
        return check(name, value)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc


def _count(name: str, value) -> int:
    """Whole number of at least 2 (a Python or NumPy integer, not a boolean)."""
    if (isinstance(value, (bool, np.bool_, np.timedelta64))
            or not isinstance(value, (int, np.integer)) or value < 2):
        raise ValueError(f"{name} must be an integer of at least 2, got {value!r}")
    count = int(value)
    # leggauss builds a square matrix. Phase samples use at least one float each.
    size = count**2 if name == "n_z" else count
    if size > np.iinfo(np.intp).max // np.dtype(float).itemsize:
        raise ValueError(f"{name} is too large to index")
    return count
