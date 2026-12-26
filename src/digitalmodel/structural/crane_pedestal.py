"""Crane pedestal shell section check (W2 step 1, #6733).

Stresses in a circular tubular pedestal shell at one section under the crane
reactions: axial force ``N``, overturning moment ``M``, horizontal shear ``V``
and slewing torque ``T``. Any consistent units (e.g. N and m). Signs of the
loads do not matter; magnitudes are used.

Closed-form section mechanics (Gere and Goodno, Mechanics of Materials, 8th
ed., 2013; section numbers assumed, not checked against the book):

* ``A = pi (Ro^2 - Ri^2)``, ``I = pi/4 (Ro^4 - Ri^4)``, ``J = 2 I``;
* axial ``sa = N / A``; bending ``sb = M Ro / I``; torsion ``tt = T Ro / J``;
* transverse shear at the neutral axis of a circular tube
  ``tv = k V / A`` with ``k = 4/3 (Ro^2 + Ro Ri + Ri^2) / (Ro^2 + Ri^2)``
  (``k`` runs from 4/3 for a solid circle to 2 for a thin tube);
* envelope von Mises ``svm = sqrt((sa + sb)^2 + 3 (tv + tt)^2)``: peak normal
  and peak shear stresses are added as if they act at one point, so ``svm``
  is an upper bound on the von Mises stress at any point of the section;
* utilisation ``UC = svm / allowable_stress``.

The allowable stress is an input: the user takes it from the governing rule
(for example the ABS lifting appliance guide in force for the crane); this
module states no rule value.

Accepted domain: real, finite scalars (Python or NumPy, not boolean); the
diameter, the wall thickness and the allowable stress are positive and
``2 t < Do``; loads are any finite value.
"""

from __future__ import annotations

import math
from dataclasses import dataclass

from digitalmodel.common.validate import finite, positive

__all__ = ["PedestalShellResult", "shear_stress_factor", "pedestal_shell_check"]


@dataclass(frozen=True)
class PedestalShellResult:
    area: float
    second_moment: float
    axial_stress: float
    bending_stress: float
    shear_stress: float
    torsion_stress: float
    von_mises_stress: float
    utilisation: float


def shear_stress_factor(outer_radius: float, inner_radius: float) -> float:
    """Peak-to-mean transverse shear ratio ``k`` of a circular tube, ``0 <= Ri < Ro``."""
    ro = positive("outer_radius", outer_radius)
    ri = finite("inner_radius", inner_radius)
    if not 0.0 <= ri < ro:
        raise ValueError(f"inner_radius must satisfy 0 <= Ri < Ro, got {ri!r}")
    return 4.0 / 3.0 * (ro * ro + ro * ri + ri * ri) / (ro * ro + ri * ri)


def pedestal_shell_check(
    outer_diameter: float,
    wall_thickness: float,
    axial_force: float,
    bending_moment: float,
    shear_force: float,
    torque: float,
    allowable_stress: float,
) -> PedestalShellResult:
    """Envelope von Mises stress and utilisation of a tubular pedestal section."""
    do = positive("outer_diameter", outer_diameter)
    t = positive("wall_thickness", wall_thickness)
    if 2.0 * t >= do:
        raise ValueError(f"wall_thickness must be less than outer_diameter / 2, got {t!r}")
    n = abs(finite("axial_force", axial_force))
    m = abs(finite("bending_moment", bending_moment))
    v = abs(finite("shear_force", shear_force))
    tq = abs(finite("torque", torque))
    allow = positive("allowable_stress", allowable_stress)

    ro = do / 2.0
    ri = ro - t
    area = math.pi * (ro * ro - ri * ri)
    inertia = math.pi / 4.0 * (ro**4 - ri**4)
    sa = n / area
    sb = m * ro / inertia
    tv = shear_stress_factor(ro, ri) * v / area
    tt = tq * ro / (2.0 * inertia)
    svm = math.sqrt((sa + sb) ** 2 + 3.0 * (tv + tt) ** 2)
    return PedestalShellResult(area, inertia, sa, sb, tv, tt, svm, svm / allow)
