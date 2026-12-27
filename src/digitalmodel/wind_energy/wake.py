"""Wake layer: engineering wake models and the farm power table.

Two steady engineering models, both with root-sum-square superposition of
deficits (Katic et al. 1986):

* ``jensen``   top hat wake (Jensen 1983; Katic et al. 1986). The deficit
  fraction is (1 - sqrt(1 - Ct)) (D / (D + 2 k x))^2 times the share of the
  downstream rotor area inside the wake.
* ``gaussian`` self-similar Gaussian wake (Bastankhah and Porte-Agel 2014):
  sigma = k* x + eps D, eps = 0.2 sqrt(beta),
  beta = 0.5 (1 + sqrt(1 - Ct)) / sqrt(1 - Ct),
  C = 1 - sqrt(1 - Ct / (8 (sigma / D)^2)), averaged over the rotor disc.

Root-sum-square superposition is used for both models (Bastankhah and
Porte-Agel's paper uses a linear sum for the Gaussian model). Deficits are
fractions of the free stream speed, with the upstream thrust
coefficient taken at its own waked speed, as in the default formulation of
the open-source PyWake (DTU, MIT licence) NOJ and Bastankhah models.

Wind direction follows the meteorological convention: the direction the wind
comes from, degrees clockwise from north. Layout x is east, y is north.
"""

from __future__ import annotations

from dataclasses import dataclass

import numpy as np

from .power_curve import PowerCurve
from digitalmodel.common import validate as _v


@dataclass
class Layout:
    """Turbine positions in metres (x east, y north)."""

    x: np.ndarray
    y: np.ndarray

    def __post_init__(self) -> None:
        self.x = np.asarray(self.x, dtype=float)
        self.y = np.asarray(self.y, dtype=float)

    @property
    def n(self) -> int:
        return int(self.x.size)


def grid_layout(n_rows: int, n_cols: int, spacing_x_m: float, spacing_y_m: float,
                rotation_deg: float = 0.0) -> Layout:
    """Regular grid: ``n_cols`` turbines along x per row, ``n_rows`` rows along y.

    ``rotation_deg`` turns the whole grid clockwise about its centre.
    """
    if n_cols == 1:  # one column: zero x spacing gives no coincident turbines
        _v.non_negative("spacing_x_m", spacing_x_m)
    else:
        _v.positive("spacing_x_m", spacing_x_m)
    if n_rows == 1:
        _v.non_negative("spacing_y_m", spacing_y_m)
    else:
        _v.positive("spacing_y_m", spacing_y_m)
    _v.finite("rotation_deg", rotation_deg)
    ix, iy = np.meshgrid(np.arange(n_cols), np.arange(n_rows))
    x = (ix.ravel() - (n_cols - 1) / 2.0) * spacing_x_m
    y = (iy.ravel() - (n_rows - 1) / 2.0) * spacing_y_m
    a = np.radians(rotation_deg)
    return Layout(x * np.cos(a) + y * np.sin(a), -x * np.sin(a) + y * np.cos(a))


def circle_overlap_fraction(r_wake, r_rotor: float, d):
    """Share of a rotor disc (radius r_rotor) inside a wake disc (radius r_wake).

    ``d`` is the distance between centres. Vectorised over r_wake and d.
    """
    R = np.asarray(r_wake, dtype=float)
    r = float(r_rotor)
    d = np.abs(np.asarray(d, dtype=float))
    R, d = np.broadcast_arrays(R, d)
    out = np.zeros(R.shape)
    full = d <= (R - r)
    out[full] = 1.0
    part = (d < R + r) & ~full
    if np.any(part):
        Rp, dp = R[part], np.maximum(d[part], 1e-9)
        a1 = np.clip((dp**2 + r**2 - Rp**2) / (2 * dp * r), -1.0, 1.0)
        a2 = np.clip((dp**2 + Rp**2 - r**2) / (2 * dp * Rp), -1.0, 1.0)
        area = (r**2 * np.arccos(a1) + Rp**2 * np.arccos(a2)
                - 0.5 * np.sqrt(np.clip((-dp + r + Rp) * (dp + r - Rp) * (dp - r + Rp) * (dp + r + Rp), 0, None)))
        out[part] = area / (np.pi * r**2)
    return out


def _rotor_points(n_r: int = 4, n_t: int = 8):
    """Equal-area sample points on a unit-radius disc (rings by area, no centre point)."""
    radii = np.sqrt((np.arange(n_r) + 0.5) / n_r)
    th = np.linspace(0.0, 2 * np.pi, n_t, endpoint=False)
    R, T = np.meshgrid(radii, th)
    return R.ravel() * np.cos(T.ravel()), R.ravel() * np.sin(T.ravel())


_PY, _PZ = _rotor_points()


def jensen_deficit(ct, dx, dr, D: float, k: float):
    """Top hat deficit fraction at a downstream rotor (zero upstream)."""
    ct = np.clip(ct, 0.0, 0.9999)
    dx = np.asarray(dx, dtype=float)
    pos = dx > 0.0
    r_w = D / 2.0 + k * np.where(pos, dx, 0.0)
    core = (1.0 - np.sqrt(1.0 - ct)) * (D / (D + 2.0 * k * np.where(pos, dx, 0.0))) ** 2
    return np.where(pos, core * circle_overlap_fraction(r_w, D / 2.0, dr), 0.0)


def gaussian_deficit(ct, dx, dr, D: float, k: float):
    """Bastankhah and Porte-Agel (2014) deficit fraction, rotor averaged."""
    ct = np.clip(np.asarray(ct, dtype=float), 0.0, 0.9999)
    dx = np.asarray(dx, dtype=float)
    pos = dx > 0.0
    sq = np.sqrt(1.0 - ct)
    beta = 0.5 * (1.0 + sq) / sq
    eps = 0.2 * np.sqrt(beta)
    sigma_d = k * np.where(pos, dx, 0.0) / D + eps  # sigma / D
    c = 1.0 - np.sqrt(np.clip(1.0 - ct / (8.0 * sigma_d**2), 0.0, None))
    # rotor average of exp(-r^2 / 2 sigma^2) over sample points
    dr = np.asarray(dr, dtype=float)
    width = sigma_d[..., None] * D
    arg = (dr[..., None] + _PY * D / 2.0) / width
    arg *= arg  # in place: the arrays hold every rotor point
    zz = (_PZ * D / 2.0) / width
    zz *= zz
    arg += zz
    arg *= -0.5
    shape = np.exp(arg, out=arg).mean(axis=-1)
    return np.where(pos, c * shape, 0.0)


MODELS = {"jensen": jensen_deficit, "gaussian": gaussian_deficit}
DEFAULT_K = {"jensen": 0.04, "gaussian": 0.04}


def turbine_speeds(layout: Layout, curve, direction_deg: float, speeds,
                   model: str = "jensen", k: float | None = None) -> np.ndarray:
    """Effective hub speed at every turbine, array [n_speed, n_turbine].

    ``speeds`` are free stream hub height speeds for one direction.
    """
    deficit = MODELS[model]
    k = DEFAULT_K[model] if k is None else k
    U = np.atleast_1d(np.asarray(speeds, dtype=float))
    th = np.radians(_v.finite("direction_deg", direction_deg))
    ex, ey = -np.sin(th), -np.cos(th)  # unit vector pointing downwind
    s = layout.x * ex + layout.y * ey  # downwind coordinate
    c = -layout.x * ey + layout.y * ex  # crosswind coordinate
    order = np.argsort(s, kind="stable")
    D = curve.rotor_diameter_m
    u_all = np.repeat(U[:, None], layout.n, axis=1)
    # a free stream speed without thrust has no wake: every turbine sees it unchanged
    live = curve.thrust_coefficient(U) != 0.0
    U, u_eff = U[live], u_all[live]
    ct_up = np.zeros_like(u_eff)
    done: list[int] = []
    for j in order:
        if done:
            up = np.array(done)
            dx = s[j] - s[up]
            dr = c[j] - c[up]
            frac = deficit(ct_up[:, up], np.broadcast_to(dx, ct_up[:, up].shape),
                           np.broadcast_to(dr, ct_up[:, up].shape), D, k)
            u_eff[:, j] = U * (1.0 - np.sqrt((frac**2).sum(axis=1)))
        ct_up[:, j] = curve.thrust_coefficient(u_eff[:, j])
        done.append(j)
    u_all[live] = u_eff
    return u_all


@dataclass
class FarmTable:
    """Turbine power [direction, speed, turbine] in kW on a regular grid."""

    directions_deg: np.ndarray
    speeds: np.ndarray
    turbine_power_kw: np.ndarray
    free_power_kw: np.ndarray  # [speed], one unwaked turbine

    @property
    def farm_power_kw(self) -> np.ndarray:
        return self.turbine_power_kw.sum(axis=-1)

    def _lookup(self, values, u, d):
        u = np.asarray(u, dtype=float)
        d = _v.finite_values("direction_deg", d)
        step = self.directions_deg[1] - self.directions_deg[0]
        idx = np.rint(np.mod(d, 360.0) / step).astype(int) % self.directions_deg.size
        su = np.clip(u, self.speeds[0], self.speeds[-1])
        j = np.clip(np.searchsorted(self.speeds, su) - 1, 0, self.speeds.size - 2)
        w = (su - self.speeds[j]) / (self.speeds[j + 1] - self.speeds[j])
        out = values[idx, j] * (1 - w[..., None] if values.ndim == 3 else 1 - w) \
            + values[idx, j + 1] * (w[..., None] if values.ndim == 3 else w)
        return out

    def farm_power(self, u, d):
        """Farm power, kW, for paired free stream speed and direction records."""
        u = np.asarray(u, dtype=float)
        p = self._lookup(self.farm_power_kw, u, d)
        return np.where((u > self.speeds[-1]) | (u < self.speeds[0]), 0.0, p)

    def turbine_power(self, u, d):
        """Per turbine power, kW, array [record, turbine]."""
        u = np.asarray(u, dtype=float)
        p = self._lookup(self.turbine_power_kw, u, d)
        return np.where(((u > self.speeds[-1]) | (u < self.speeds[0]))[..., None], 0.0, p)


def direction_weights(sigma_deg: float, half_width_deg: float = 0.0):
    """Offsets (1 degree grid) and weights for direction uncertainty.

    A uniform bin of +/- ``half_width_deg`` convolved with a Gaussian of
    standard deviation ``sigma_deg``. ``sigma_deg = 0`` gives the plain bin.
    """
    _v.non_negative("sigma_deg", sigma_deg)
    _v.non_negative("half_width_deg", half_width_deg)
    if sigma_deg <= 0.0:
        off = np.arange(-half_width_deg, half_width_deg + 1e-9, 1.0) if half_width_deg > 0 else np.array([0.0])
        return off, np.full(off.size, 1.0 / off.size)
    reach = np.ceil(3.0 * sigma_deg + half_width_deg)
    off = np.arange(-reach, reach + 1e-9, 1.0)
    inner = np.linspace(-half_width_deg, half_width_deg, 11) if half_width_deg > 0 else np.array([0.0])
    w = np.exp(-0.5 * ((off[:, None] - inner[None, :]) / sigma_deg) ** 2).mean(axis=1)
    return off, w / w.sum()


def direction_averaged_speeds(layout: Layout, curve, direction_deg: float, speeds, model: str = "gaussian",
                              k: float | None = None, sigma_deg: float = 5.0, half_width_deg: float = 0.0):
    """Turbine speeds averaged (in power, then back to speed) over direction uncertainty.

    Returns the cube-mean effective speed [n_speed, n_turbine], the quantity a
    below-rated power comparison uses.
    """
    off, w = direction_weights(sigma_deg, half_width_deg)
    acc = 0.0
    for o, wi in zip(off, w):
        acc = acc + wi * turbine_speeds(layout, curve, direction_deg + o, speeds, model, k) ** 3
    return acc ** (1.0 / 3.0)


_KEPT_TABLES: dict = {}  # arrays of the last farm tables, by the value of every input
_KEPT_MAX = 8


def farm_table(layout: Layout, curve, model: str = "gaussian", k: float | None = None,
               direction_step_deg: float = 1.0, direction_sigma_deg: float = 5.0,
               speeds=None) -> FarmTable:
    """Tabulate turbine power over directions and free stream speeds.

    Each direction value averages turbine power over a Gaussian direction
    uncertainty of ``direction_sigma_deg`` (wind veer within the hour and
    sensor error). Without it the narrow-sector wake deficits are too deep
    against measured data (see the Horns Rev 1 test).

    A case is often run again with only its cost or wind record changed, so the
    last tables are kept and reused when every input is equal. Their arrays are
    read-only.

    Accepted inputs: ``speeds`` None or a one-dimensional array of finite,
    non-negative speeds (m/s), possibly empty, which gives tables with no
    speed column; ``direction_step_deg`` finite and positive;
    ``direction_sigma_deg`` finite and non-negative; ``k`` None or finite and
    positive. Booleans, NaN, masked entries, time values, complex input and
    text are refused (``digitalmodel.common.validate``).
    """
    _v.positive("direction_step_deg", direction_step_deg)
    _v.non_negative("direction_sigma_deg", direction_sigma_deg)
    if k is not None:
        _v.positive("k", k)
    if speeds is None:
        speeds = np.arange(0.0, curve.cut_out + 0.5, 0.5)
    else:
        speeds = _v.non_negative_values("speeds", speeds)
        if speeds.ndim != 1:
            raise ValueError(f"speeds must be one-dimensional, got shape {speeds.shape}")
    # Sample both sides of each discontinuity so no interval smears the step.
    lo, hi = curve.cut_in, curve.cut_out
    boundaries = [np.nextafter(lo, -np.inf), lo, hi, np.nextafter(hi, np.inf)]
    if speeds.size:  # an empty grid stays empty: a table with no speed columns
        speeds = np.union1d(speeds, [u for u in boundaries if speeds.min() <= u <= speeds.max()])
    k = DEFAULT_K[model] if k is None else k
    if type(curve) is not PowerCurve:  # its methods may use more than the table
        return FarmTable(*_tabulate(layout, curve, model, k, direction_step_deg, direction_sigma_deg, speeds))
    arrays = (layout.x, layout.y, curve.wind_speed, curve.power_kw, curve.ct, speeds)
    key = (model, MODELS[model], k, direction_step_deg, direction_sigma_deg, curve.rotor_diameter_m,
           *((a.shape, a.tobytes()) for a in arrays))
    if key not in _KEPT_TABLES:
        table = _tabulate(layout, curve, model, k, direction_step_deg, direction_sigma_deg, speeds.copy())
        while len(_KEPT_TABLES) >= _KEPT_MAX:
            _KEPT_TABLES.pop(next(iter(_KEPT_TABLES)))
        # Keep immutable bytes, not arrays (#2313). setflags(write=False) on an
        # array that owns its data can be undone by any caller, and a shared
        # header lets a caller reshape the kept table in place.
        _KEPT_TABLES[key] = tuple((a.tobytes(), a.dtype, a.shape) for a in table)
    return FarmTable(*(_kept_array(*kept) for kept in _KEPT_TABLES[key]))


def _kept_array(data: bytes, dtype, shape) -> np.ndarray:
    """A fresh read-only header over immutable kept bytes.

    NumPy cannot make an array writable when its ultimate base is a ``bytes``
    object, and each call gets its own header, so shape or dtype changes do
    not reach the kept table. https://numpy.org/doc/stable/reference/generated/numpy.ndarray.flags.html
    """
    return np.ndarray(shape, dtype=dtype, buffer=data)


def _tabulate(layout, curve, model, k, direction_step_deg, direction_sigma_deg, speeds) -> tuple:
    """The four arrays of a :class:`FarmTable`."""
    dirs = np.arange(0.0, 360.0, direction_step_deg)
    off, w = direction_weights(direction_sigma_deg)
    fine = np.arange(0.0, 360.0, 1.0)
    p_fine = np.empty((fine.size, speeds.size, layout.n))
    for i, d in enumerate(fine):
        p_fine[i] = curve.power(turbine_speeds(layout, curve, d, speeds, model, k))
    tp = np.empty((dirs.size, speeds.size, layout.n))
    for i, d in enumerate(dirs):
        idx = np.rint(np.mod(d + off, 360.0)).astype(int) % 360
        tp[i] = np.tensordot(w, p_fine[idx], axes=(0, 0))
    return dirs, speeds, tp, curve.power(speeds)
