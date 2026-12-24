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

Source status: static equilibrium and the rigid-cap formula are textbook
statics; no standard clause is claimed. Load sharing between stoppers is
not modelled (issue #6734, later step).
"""

from __future__ import annotations

from dataclasses import dataclass

import numpy as np

from digitalmodel.common.validate import finite, finite_values, non_negative, positive

__all__ = ["LOAD_SHARING_ASSUMPTION", "SupportForces", "support_forces"]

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
