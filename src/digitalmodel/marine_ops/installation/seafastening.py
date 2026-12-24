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
  by compression-only plan springs on a rigid cargo, solved by minimising
  the spring energy (Newton steps with an exact line search).
* Lashings (``lashing_loads``): the same solver with tension-only axial
  springs; each tension is resolved into its plan and vertical components.
* Stoppers and lashings together (``restraint_loads``): the same solver on
  both sets at once; each takes its stiffness times its own shortening, so
  both stiffness sets are required inputs.
* Capacity (``capacity_check``): utilisation ``u_i = D_i / C_i`` of each
  demand against a capacity stated by value, with the criterion (code,
  clause, edition) given by the caller; no capacity or criterion is assumed.

Source status: static equilibrium, the rigid-cap formula and the linear
spring energy minimum are textbook statics; no standard clause is claimed.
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
    "CapacityCheck",
    "LASHING_ASSUMPTION",
    "LOAD_SHARING_ASSUMPTION",
    "LashingLoads",
    "RESTRAINT_ASSUMPTION",
    "RestraintLoads",
    "STOPPER_ASSUMPTION",
    "StopperLoads",
    "SupportForces",
    "capacity_check",
    "lashing_loads",
    "restraint_loads",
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
    stoppers in contact, ``K d = P`` with ``K = sum k_i g_i g_i^T`` and
    ``P = (F_x, F_y, x_g F_y - y_g F_x)``; ``f_i = -k_i g_i . d`` for the
    stoppers pressed by the plan move ``d``, which minimises the spring energy
    (``_one_way_share``). Raises ValueError when the stoppers cannot hold the
    load.
    """
    fx, fy, cog = _plan_load(horizontal_x_n, horizontal_y_n, cog_xy_m)
    g = _stopper_rows(stoppers_m)
    k = _stiffness(stiffness_n_m, len(g))
    return StopperLoads(loads_n=_one_way_share(g, k, fx, fy, cog, "stoppers"))


def _plan_load(horizontal_x_n: object, horizontal_y_n: object, cog_xy_m: object):
    fx = finite("horizontal_x_n", horizontal_x_n)
    fy = finite("horizontal_y_n", horizontal_y_n)
    cog = finite_values("cog_xy_m", cog_xy_m)
    if cog.shape != (2,):
        raise ValueError(f"cog_xy_m must hold 2 values, got shape {cog.shape}")
    return fx, fy, cog


def _stopper_rows(stoppers_m: object) -> np.ndarray:
    stops = finite_values("stoppers_m", stoppers_m)
    if stops.ndim != 2 or stops.shape[1] != 4 or stops.shape[0] < 1:
        raise ValueError(f"stoppers_m must be an (n, 4) array with n >= 1, got shape {stops.shape}")
    length = np.hypot(stops[:, 2], stops[:, 3])
    if (length == 0.0).any():
        raise ValueError("each stopper direction (n_x, n_y) must be non-zero")
    nx, ny = stops[:, 2] / length, stops[:, 3] / length
    return np.column_stack([nx, ny, stops[:, 0] * ny - stops[:, 1] * nx])


def _lashing_rows(lashings_m: object) -> tuple[np.ndarray, np.ndarray]:
    lash = finite_values("lashings_m", lashings_m)
    if lash.ndim != 2 or lash.shape[1] != 6 or lash.shape[0] < 1:
        raise ValueError(f"lashings_m must be an (n, 6) array with n >= 1, got shape {lash.shape}")
    span = lash[:, 3:] - lash[:, :3]
    length = np.linalg.norm(span, axis=1)
    if (length == 0.0).any():
        raise ValueError("each lashing must join two different points")
    e = span / length[:, None]
    return np.column_stack([e[:, 0], e[:, 1], lash[:, 0] * e[:, 1] - lash[:, 1] * e[:, 0]]), e


def _stiffness(stiffness_n_m: object, count: int, required: bool = False) -> np.ndarray:
    if stiffness_n_m is None and not required:
        return np.ones(count)
    k = non_negative_values("stiffness_n_m", stiffness_n_m)
    if k.shape != (count,) or (k <= 0.0).any():
        raise ValueError(f"stiffness_n_m must hold {count} values > 0")
    return k


def _one_way_share(g: np.ndarray, k: np.ndarray, fx: float, fy: float, cog: np.ndarray,
                   what: str) -> np.ndarray:
    """Share the plan load between one-way springs (rows of ``g``).

    Minimises the convex energy ``sum k_i min(g_i . d, 0)^2 / 2 - P . d`` over
    the plan move ``d``; its gradient is minus the equilibrium residual, so a
    zero gradient is the spring solution ``f_i = k_i max(-g_i . d, 0)``. Each
    step is the Newton step on the springs in contact, or, when they leave a
    mechanism that the load drives, the free motion itself; an exact line
    search along the step picks up every spring the motion presses. A free
    motion that the load drives and that no spring resists means no
    equilibrium exists (#6900 follow-up).
    """
    load = np.array([fx, fy, cog[0] * fy - cog[1] * fx])
    scale = float(np.abs(load).max())
    if scale == 0.0:
        return np.zeros(len(g))
    p = load / scale
    kn = k / k.max()
    norm_g = np.linalg.norm(g, axis=1)
    d = best = np.zeros(3)
    best_error, settled = np.inf, 0
    for _ in range(100 + 10 * len(g)):
        a = g @ d
        on = a < 0.0
        grad = (kn[on] * a[on]) @ g[on] - p
        error = float(np.abs(grad).max())
        if error < best_error:
            best, best_error = d, error
        # Two Newton steps in a row that stay in one contact set: roundoff floor.
        if error <= 1e-13 or settled >= 2:
            break
        w, v = np.linalg.eigh((kn[on, None] * g[on]).T @ g[on])
        rank = w > 1e-12 * max(float(w.max()), 1e-300)
        free = v[:, ~rank] @ (v[:, ~rank].T @ grad)
        newton = np.linalg.norm(free) <= 1e-10
        if newton:
            step = -v[:, rank] @ ((v[:, rank].T @ grad) / w[rank])
        else:
            step = -free
        b = g @ step
        b[np.abs(b) <= 1e-12 * norm_g * np.linalg.norm(step)] = 0.0
        t = _line_search(a, b, kn, float(p @ step))
        if t is None:
            raise ValueError(f"the {what} cannot hold the load (a free motion is not resisted)")
        d = d + t * step
        stayed = newton and abs(t - 1.0) <= 1e-6 and np.array_equal(g @ d < 0.0, on)
        settled = settled + 1 if stayed else 0
    forces = kn * np.maximum(-(g @ best), 0.0)
    if np.abs(forces @ g + p).max() > 1e-6:
        raise ValueError(f"the {what} cannot hold the load (no equilibrium with one-way springs)")
    return forces * scale


def _line_search(a: np.ndarray, b: np.ndarray, k: np.ndarray, p_step: float) -> float | None:
    """Smallest t > 0 with ``sum k_i min(a_i + t b_i, 0) b_i = p_step``; None if unbounded.

    The left side is continuous, piecewise linear and non-decreasing in t.
    """
    def slope_at(t: float) -> tuple[float, float]:
        on = a + t * b < 0.0
        return float((k[on] * (a[on] + t * b[on])) @ b[on]) - p_step, float(k[on] @ b[on] ** 2)

    with np.errstate(divide="ignore", invalid="ignore"):
        cuts = np.where(b != 0.0, -a / b, -1.0)
    cuts = np.unique(cuts[cuts > 0.0])
    start = 0.0
    for end in [*cuts, np.inf]:
        mid = start + 1.0 if end == np.inf else 0.5 * (start + end)
        value, rate = slope_at(mid)
        if rate > 0.0:
            root = mid - value / rate
            if root <= end:
                return max(root, start)
        elif value >= 0.0:
            return start
        start = end
    return None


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
    a plan move ``d`` stretches lashing i by ``-g_i . d``: the same solver
    as ``stopper_loads`` with tension for compression. Each lashing puts
    ``T_i e_i`` on the cargo; ``-T_i e_z`` presses it down (negative pulls up).
    Raises ValueError when the lashings cannot hold the load.
    """
    fx, fy, cog = _plan_load(horizontal_x_n, horizontal_y_n, cog_xy_m)
    g, e = _lashing_rows(lashings_m)
    k = _stiffness(stiffness_n_m, len(g))
    tension = _one_way_share(g, k, fx, fy, cog, "lashings")
    forces = tension[:, None] * e
    return LashingLoads(tensions_n=tension, forces_on_cargo_n=forces, vertical_down_n=-forces[:, 2])


RESTRAINT_ASSUMPTION = (
    "Rigid cargo moving in plan only on linear stopper springs (compression only) and "
    "straight linear lashings (tension only) at the stated stiffnesses; horizontal loads "
    "act at the CoG. Friction carries nothing; the vertical lashing components press "
    "the cargo on its supports."
)


@dataclass(frozen=True)
class RestraintLoads:
    """Stopper loads and lashing tensions (N) when both hold the cargo, in input order."""

    stopper_loads_n: np.ndarray
    lashing_tensions_n: np.ndarray
    lashing_forces_on_cargo_n: np.ndarray
    lashing_vertical_down_n: np.ndarray
    assumption: str = RESTRAINT_ASSUMPTION

    @property
    def total_lashing_vertical_down_n(self) -> float:
        return float(self.lashing_vertical_down_n.sum())


def restraint_loads(
    horizontal_x_n: float,
    horizontal_y_n: float,
    cog_xy_m: object,
    stoppers_m: object,
    lashings_m: object,
    stopper_stiffness_n_m: object,
    lashing_stiffness_n_m: object,
) -> RestraintLoads:
    """Share the horizontal cargo loads between stoppers and lashings together.

    Accepted inputs: as ``stopper_loads`` and ``lashing_loads`` (each set
    n >= 1), except that both stiffness sets are required: one finite value
    > 0 (N/m) per stopper and per lashing, because their ratio sets the share.

    The stopper rows and lashing rows ``g_i`` go into one ``_one_way_share``
    solve: one plan move ``d`` gives ``f_i = k_i max(-g_i . d, 0)`` for every
    element. Raises ValueError when the two sets together cannot hold the load.
    """
    fx, fy, cog = _plan_load(horizontal_x_n, horizontal_y_n, cog_xy_m)
    g_s = _stopper_rows(stoppers_m)
    g_l, e = _lashing_rows(lashings_m)
    k_s = _stiffness(stopper_stiffness_n_m, len(g_s), required=True)
    k_l = _stiffness(lashing_stiffness_n_m, len(g_l), required=True)
    f = _one_way_share(np.vstack([g_s, g_l]), np.concatenate([k_s, k_l]), fx, fy, cog,
                       "stoppers and lashings")
    stop, tension = f[:len(g_s)], f[len(g_s):]
    forces = tension[:, None] * e
    return RestraintLoads(stopper_loads_n=stop, lashing_tensions_n=tension,
                          lashing_forces_on_cargo_n=forces, lashing_vertical_down_n=-forces[:, 2])


@dataclass(frozen=True)
class CapacityCheck:
    """Utilisation (-) and margin (N) of each element, with the criterion it was checked to."""

    utilisation: np.ndarray
    margin_n: np.ndarray
    criterion: str

    @property
    def governing_index(self) -> int:
        return int(np.argmax(self.utilisation))

    @property
    def max_utilisation(self) -> float:
        return float(self.utilisation.max())

    @property
    def passes(self) -> bool:
        return self.max_utilisation <= 1.0


def capacity_check(demand_n: object, capacity_n: object, criterion: str) -> CapacityCheck:
    """Check each seafastening demand against a capacity stated by value.

    Accepted inputs: ``demand_n`` a 1-D array of n >= 1 finite values >= 0
    (for example ``np.maximum(reactions_n, 0)``, ``uplift_n``, stopper loads
    or lashing tensions); ``capacity_n`` one finite value > 0 for every
    element, or n of them (the allowable or design capacity already
    factored as the criterion requires); ``criterion`` one line of text,
    not blank, naming the code, clause and edition the capacity comes from.

    ``u_i = D_i / C_i`` and ``margin_i = C_i - D_i``; the check passes when
    ``max u_i <= 1``.
    """
    if not isinstance(criterion, str) or not criterion.strip() or not criterion.isprintable():
        raise ValueError(f"criterion must be one line of text naming the code, clause and edition, got {criterion!r}")
    demand = non_negative_values("demand_n", demand_n)
    if demand.ndim != 1 or demand.size < 1:
        raise ValueError(f"demand_n must be a 1-D array with n >= 1, got shape {demand.shape}")
    capacity = non_negative_values("capacity_n", capacity_n)
    if capacity.shape not in ((), demand.shape) or (capacity <= 0.0).any():
        raise ValueError(f"capacity_n must be one value > 0 or {demand.size} values > 0, got shape {capacity.shape}")
    capacity = np.broadcast_to(capacity, demand.shape)
    return CapacityCheck(utilisation=demand / capacity, margin_n=capacity - demand, criterion=criterion.strip())
