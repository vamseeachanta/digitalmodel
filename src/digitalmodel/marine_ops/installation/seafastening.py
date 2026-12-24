"""Seafastening support forces for a rigid cargo under transport accelerations.

Quasi-static rigid-body statics; one cargo on n >= 3 deck supports, SI units.

* Inertia loads: ``F_x = m a_x``, ``F_y = m a_y`` (horizontal, vessel axes)
  and ``N = m a_z`` with ``a_z`` the total downward vertical acceleration,
  gravity included (for example ``g + a_heave``). The acceleration basis is an
  input (DNV-ST-N001 or a motion analysis); none is assumed here.
* Support reactions by the rigid-cap (pile-group or bolt-group) elastic
  formula: equal vertical stiffness at every support, so ``R_i = a + b u_i + c v_i``
  with ``(u_i, v_i)`` measured from the support centroid. Equilibrium fixes
  ``a = N / n`` and ``[I_uu I_uv; I_uv I_vv] [b c]^T = [N u_g + F_x z_g, N v_g + F_y z_g]^T``.
* Uplift at a support is ``max(-R_i, 0)``. The linear distribution holds with
  uplift only when tie-downs carry tension at the same stiffness; the result
  states this.
* Sliding: friction is off unless ``friction_coefficient`` is given. The
  stopper demand is ``max(hypot(F_x, F_y) - mu max(N, 0), 0)``.

* Stoppers (``stopper_loads``): the horizontal loads at the CoG are shared
  by compression-only plan springs on a rigid cargo, solved by an active set.
* Lashings (``lashing_loads``): the same active set with tension-only axial
  springs; each tension is resolved into its plan and vertical components.
  Stoppers and lashings acting together are not modelled yet (#6734).

Source status: static equilibrium, the rigid-cap formula and the linear
spring active set are textbook statics; no standard clause is claimed.
"""

from __future__ import annotations

from dataclasses import dataclass

import numpy as np

from digitalmodel.common.validate import (
    finite,
    finite_values,
    non_negative,
    non_negative_values,
    positive,
)

__all__ = [
    "LASHING_ASSUMPTION",
    "LOAD_SHARING_ASSUMPTION",
    "LashingLoads",
    "STOPPER_ASSUMPTION",
    "StopperLoads",
    "SupportForces",
    "lashing_loads",
    "stopper_loads",
    "support_forces",
]

LOAD_SHARING_ASSUMPTION = (
    "Rigid cargo on supports of equal vertical stiffness; reactions vary linearly "
    "over the footprint. Negative reactions are uplift and need tie-downs of the "
    "same stiffness. Friction is off unless stated."
)


@dataclass(frozen=True)
class SupportForces:
    """Support reactions (N, positive in compression) and cargo inertia loads (N)."""

    reactions_n: np.ndarray
    uplift_n: np.ndarray
    horizontal_x_n: float
    horizontal_y_n: float
    vertical_n: float
    sliding_demand_n: float
    assumption: str = LOAD_SHARING_ASSUMPTION

    @property
    def has_uplift(self) -> bool:
        return bool((self.uplift_n > 0.0).any())


def support_forces(
    mass_kg: float,
    cog_m: object,
    supports_xy_m: object,
    accelerations_m_s2: object,
    friction_coefficient: float = 0.0,
) -> SupportForces:
    """Reactions at each deck support from cargo mass, centre and accelerations.

    Accepted inputs: ``mass_kg`` finite and > 0; ``cog_m`` three finite values
    (x, y, height above the support plane >= 0); ``supports_xy_m`` an (n, 2)
    array of finite values, n >= 3, not all on one line;
    ``accelerations_m_s2`` three finite values (a_x, a_y, a_z downward with
    gravity); ``friction_coefficient`` finite and >= 0.
    """
    mass = positive("mass_kg", mass_kg)
    mu = non_negative("friction_coefficient", friction_coefficient)
    cog = finite_values("cog_m", cog_m)
    if cog.shape != (3,):
        raise ValueError(f"cog_m must hold 3 values, got shape {cog.shape}")
    non_negative("cog_m height", cog[2])
    acc = finite_values("accelerations_m_s2", accelerations_m_s2)
    if acc.shape != (3,):
        raise ValueError(f"accelerations_m_s2 must hold 3 values, got shape {acc.shape}")
    xy = finite_values("supports_xy_m", supports_xy_m)
    if xy.ndim != 2 or xy.shape[1] != 2 or xy.shape[0] < 3:
        raise ValueError(f"supports_xy_m must be an (n, 2) array with n >= 3, got shape {xy.shape}")

    fx, fy, n_total = mass * acc
    centroid = xy.mean(axis=0)
    u, v = (xy - centroid).T
    inertia = np.array([[u @ u, u @ v], [u @ v, v @ v]])
    scale = max(float(np.trace(inertia)), 1.0) ** 2
    if np.linalg.det(inertia) <= 1e-12 * scale:
        raise ValueError("supports_xy_m must not lie on one line")
    ug, vg = cog[:2] - centroid
    moments = np.array([n_total * ug + fx * cog[2], n_total * vg + fy * cog[2]])
    b, c = np.linalg.solve(inertia, moments)
    reactions = n_total / len(u) + b * u + c * v
    friction = mu * max(n_total, 0.0)
    return SupportForces(
        reactions_n=reactions,
        uplift_n=np.maximum(-reactions, 0.0),
        horizontal_x_n=float(fx),
        horizontal_y_n=float(fy),
        vertical_n=float(n_total),
        sliding_demand_n=float(max(np.hypot(fx, fy) - friction, 0.0)),
    )


STOPPER_ASSUMPTION = (
    "Rigid cargo in plan on linear stopper springs that act in compression only, "
    "equal stiffness unless stated; horizontal loads act at the CoG. Friction and "
    "lashings carry nothing."
)


@dataclass(frozen=True)
class StopperLoads:
    """Compressive load (N) in each stopper, in input order."""

    loads_n: np.ndarray
    assumption: str = STOPPER_ASSUMPTION


def stopper_loads(
    horizontal_x_n: float,
    horizontal_y_n: float,
    cog_xy_m: object,
    stoppers_m: object,
    stiffness_n_m: object = None,
) -> StopperLoads:
    """Share the horizontal cargo loads between stoppers.

    Accepted inputs: forces finite (N, vessel axes, e.g. ``SupportForces``
    ``horizontal_x_n``); ``cog_xy_m`` two finite values; ``stoppers_m`` an
    (n, 4) array of finite rows ``(x, y, n_x, n_y)``, n >= 1, with ``(n_x, n_y)``
    the non-zero direction the stopper pushes on the cargo (normalised here);
    ``stiffness_n_m`` None (equal) or n finite values > 0.

    Each stopper i has the plan vector ``g_i = (n_x, n_y, x n_y - y n_x)``. For the
    active set, ``K d = P`` with ``K = sum k_i g_i g_i^T`` and
    ``P = (F_x, F_y, x_g F_y - y_g F_x)``; ``f_i = -k_i g_i . d``. Stoppers in
    tension leave the set and stoppers pressed by ``d`` join it until neither
    happens. Raises ValueError when the stoppers cannot hold the load.
    """
    fx = finite("horizontal_x_n", horizontal_x_n)
    fy = finite("horizontal_y_n", horizontal_y_n)
    cog = finite_values("cog_xy_m", cog_xy_m)
    if cog.shape != (2,):
        raise ValueError(f"cog_xy_m must hold 2 values, got shape {cog.shape}")
    stops = finite_values("stoppers_m", stoppers_m)
    if stops.ndim != 2 or stops.shape[1] != 4 or stops.shape[0] < 1:
        raise ValueError(f"stoppers_m must be an (n, 4) array with n >= 1, got shape {stops.shape}")
    length = np.hypot(stops[:, 2], stops[:, 3])
    if (length == 0.0).any():
        raise ValueError("each stopper direction (n_x, n_y) must be non-zero")
    k = _stiffness(stiffness_n_m, len(stops))
    nx, ny = stops[:, 2] / length, stops[:, 3] / length
    g = np.column_stack([nx, ny, stops[:, 0] * ny - stops[:, 1] * nx])
    return StopperLoads(loads_n=_one_way_share(g, k, fx, fy, cog, "stoppers"))


def _stiffness(stiffness_n_m: object, count: int) -> np.ndarray:
    if stiffness_n_m is None:
        return np.ones(count)
    k = non_negative_values("stiffness_n_m", stiffness_n_m)
    if k.shape != (count,) or (k <= 0.0).any():
        raise ValueError(f"stiffness_n_m must hold {count} values > 0")
    return k


def _one_way_share(g: np.ndarray, k: np.ndarray, fx: float, fy: float, cog: np.ndarray,
                   what: str) -> np.ndarray:
    """Active-set share of the plan load between one-way springs (rows of ``g``)."""
    count = len(g)
    load = np.array([fx, fy, cog[0] * fy - cog[1] * fx])
    tol = 1e-9 * max(float(np.abs(load).max()), 1.0)
    active = np.ones(count, dtype=bool)
    for _ in range(4 * count + 10):
        stiff = (k[active, None] * g[active]).T @ g[active]
        disp = np.linalg.lstsq(stiff, load, rcond=None)[0]
        forces = np.where(active, -k * (g @ disp), 0.0)
        pressed = ~active & (-(g @ disp) * k > tol)
        slack = active & (forces < -tol)
        if not (pressed.any() or slack.any()):
            break
        active = (active & ~slack) | pressed
    else:
        raise ValueError(f"{what} active set did not converge; the {what} cannot hold the load")
    forces = np.maximum(forces, 0.0)
    if np.abs(forces @ g + load).max() > 1e-6 * max(float(np.abs(load).max()), 1.0):
        raise ValueError(f"the {what} cannot hold the load (no equilibrium with one-way springs)")
    return forces


LASHING_ASSUMPTION = (
    "Rigid cargo moving in plan only on straight linear lashings that act in tension only, "
    "equal axial stiffness unless stated; horizontal loads act at the CoG. Friction and "
    "stoppers carry nothing; the vertical lashing components press the cargo on its supports."
)


@dataclass(frozen=True)
class LashingLoads:
    """Lashing tensions (N) and the forces they put on the cargo (N), in input order."""

    tensions_n: np.ndarray
    forces_on_cargo_n: np.ndarray
    vertical_down_n: np.ndarray
    assumption: str = LASHING_ASSUMPTION

    @property
    def total_vertical_down_n(self) -> float:
        return float(self.vertical_down_n.sum())


def lashing_loads(
    horizontal_x_n: float,
    horizontal_y_n: float,
    cog_xy_m: object,
    lashings_m: object,
    stiffness_n_m: object = None,
) -> LashingLoads:
    """Share the horizontal cargo loads between lashings.

    Accepted inputs: forces finite (N, vessel axes); ``cog_xy_m`` two finite
    values; ``lashings_m`` an (n, 6) array of finite rows
    ``(x_a, y_a, z_a, x_d, y_d, z_d)``, n >= 1, from the cargo point a to the
    deck point d, a != d; ``stiffness_n_m`` None (equal) or n finite axial
    stiffnesses > 0.

    With ``e_i = (d - a) / |d - a|`` and ``g_i = (e_x, e_y, x_a e_y - y_a e_x)``,
    a plan move ``d`` stretches lashing i by ``-g_i . d``: the same active set
    as ``stopper_loads`` with tension for compression. Each lashing puts
    ``T_i e_i`` on the cargo; ``-T_i e_z`` presses it down (negative pulls up).
    Raises ValueError when the lashings cannot hold the load.
    """
    fx = finite("horizontal_x_n", horizontal_x_n)
    fy = finite("horizontal_y_n", horizontal_y_n)
    cog = finite_values("cog_xy_m", cog_xy_m)
    if cog.shape != (2,):
        raise ValueError(f"cog_xy_m must hold 2 values, got shape {cog.shape}")
    lash = finite_values("lashings_m", lashings_m)
    if lash.ndim != 2 or lash.shape[1] != 6 or lash.shape[0] < 1:
        raise ValueError(f"lashings_m must be an (n, 6) array with n >= 1, got shape {lash.shape}")
    span = lash[:, 3:] - lash[:, :3]
    length = np.linalg.norm(span, axis=1)
    if (length == 0.0).any():
        raise ValueError("each lashing must join two different points")
    k = _stiffness(stiffness_n_m, len(lash))
    e = span / length[:, None]
    g = np.column_stack([e[:, 0], e[:, 1], lash[:, 0] * e[:, 1] - lash[:, 1] * e[:, 0]])
    tension = _one_way_share(g, k, fx, fy, cog, "lashings")
    forces = tension[:, None] * e
    return LashingLoads(tensions_n=tension, forces_on_cargo_n=forces, vertical_down_n=-forces[:, 2])
