"""Straight stress classification lines in a fixed local frame, mm and MPa.

Component order is xx, yy, zz, xy, yz, zx as in CalculiXResultParser.
For the shell screen x and y are tangents and z is through the wall.
See ASME VIII-2, 5-A, 5.2.2 and 5.5.6. Classification and the applicable
allowables are engineering inputs, not inferred from the stress field.
"""

from dataclasses import dataclass

import numpy as np

from digitalmodel.common.limits import within_limit


@dataclass(frozen=True)
class StressLine:
    """Component tensors at the supplied stations, except the constant mean."""

    distance: np.ndarray
    membrane: np.ndarray
    bending: np.ndarray
    membrane_bending: np.ndarray
    peak: np.ndarray


def _measurements(values):
    if any(isinstance(v, (bool, np.bool_)) for v in np.asarray(values, dtype=object).flat):
        raise ValueError("Boolean values are not measurements")
    return np.asarray(values, dtype=float)


def linearize(distance, stress) -> StressLine:
    """Preserve force and first moment of the piecewise linear tensor field.

    Distances increase from the inner to the outer surface. For q in [-1,1],
    the outer bending amplitude is 3 times the thickness average of q*stress.
    Integrate that quadratic product exactly even on a nonuniform grid.
    """
    x = _measurements(distance)
    s = _measurements(stress)
    if x.ndim != 1 or len(x) < 2 or not np.isfinite(x).all() or np.any(np.diff(x) <= 0):
        raise ValueError("Supply increasing finite distances spanning the wall")
    if s.shape != (len(x), 6) or not np.isfinite(s).all():
        raise ValueError("Supply six finite stress components at each station")
    q = 2 * (x - x[0]) / (x[-1] - x[0]) - 1
    weights = np.diff(q) / 2
    mean = (s[:-1] + s[1:]) / 2
    membrane = weights @ mean
    moment = (q[:-1] + q[1:])[:, None] * mean / 2
    moment += np.diff(q)[:, None] * np.diff(s, axis=0) / 12
    bending = q[:, None] * (3 * (weights @ moment))
    combined = membrane + bending
    return StressLine(x, membrane, bending, combined, s - combined)


def equivalent(stress):
    """Return von Mises and Tresca (principal spread) for each tensor."""
    s = _measurements(stress)
    if s.shape[-1:] != (6,) or not np.isfinite(s).all():
        raise ValueError("Expected finite stress tensors with six components")
    principal = np.linalg.eigvalsh(s[..., [[0, 3, 5], [3, 1, 4], [5, 4, 2]]])
    low, mid, high = np.moveaxis(principal, -1, 0)
    tresca = high - low
    mises = np.sqrt(((high - mid) ** 2 + (mid - low) ** 2 + tresca**2) / 2)
    return mises, tresca


def elastic_checks(
    remote: StressLine,
    local: StressLine,
    thermal: StressLine,
    *,
    allowable: float,
    s_ps: float,
) -> dict:
    """Illustrative zero-to-loaded von Mises screen with specified S and S_PS.

    Use membrane for all components and bending for the two in-surface
    normals. Combine primary and secondary tensors at matching faces before
    taking invariants. Peak stresses are excluded.
    """
    if not all(np.isfinite(v) and v > 0 for v in _measurements((allowable, s_ps))):
        raise ValueError("S and S_PS must be finite and positive")

    def faces(line):
        return line.membrane + line.bending[[0, -1]] * [1, 1, 0, 0, 0, 0]

    primary = faces(local)
    cases = {
        "Pm": (remote.membrane, allowable),
        "PL": (local.membrane, 1.5 * allowable),
        "PL+Pb": (primary, 1.5 * allowable),
        "PL+Pb+Q": (primary + faces(thermal), s_ps),
    }
    checks = {}
    for name, (stress, limit) in cases.items():
        value = float(np.max(equivalent(stress)[0]))
        checks[name] = {
            "stress": value,
            "limit": limit,
            "passes": within_limit(value, limit),
        }
    return checks
