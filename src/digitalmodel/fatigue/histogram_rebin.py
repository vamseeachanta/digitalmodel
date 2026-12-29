# ABOUTME: Re-bin a cycle histogram (to new edges or to new counts) and fit the
# ABOUTME: in-bin representative factor k that preserves the Miner damage.
"""Re-binning of a cycle histogram and a damage-equivalent representative value.

A histogram is given by its bin ``edges`` (ascending, length n + 1) and its
cycle ``counts`` (length n, each >= 0). The variable is a stress range in MPa
for :func:`histogram_damage`; the re-binning functions work on any variable.

* :func:`cumulative_fraction` - the piecewise-linear cumulative distribution
  ``F(x)``, with ``F(e_0) = 0`` and ``F(x) = 1`` for ``x >= e_n``.
* :func:`rebin_to_edges` - new counts on given edges,
  ``n'_j = N_tot (F(e'_{j+1}) - F(e'_j))``. A closing bin up to the original
  top edge is added when the new edges stop short of it; when they go past it,
  the top new bin takes the remainder. The total is preserved.
* :func:`edges_for_counts` - new edges for given counts, by the inverse of
  ``F`` at the cumulative fractions of the new counts.
* :func:`histogram_damage` - Miner damage with each bin represented by
  ``S_j = scf * thickness_factor * (lower_j + k * width_j)`` on a one- or
  two-slope S-N curve ``(log a1, m1[, log a2, m2])``.
* :func:`fit_representative_factor` - the ``k`` in [0, 1] that gives a target
  damage, by bisection; the damage increases with ``k``.

Basis: the re-binning is linear interpolation of the cumulative distribution,
an engineering method that comes from no standard. The damage sum is the
Palmgren-Miner rule (Miner 1945, J. Appl. Mech. 12, A159; reference not
confirmed in issue #7830). The S-N curve is the caller's; the tests use
DNV-RP-C203 curve D in seawater with cathodic protection (log a1 11.764, m1 3,
log a2 15.606, m2 5), whose edition and table number are not established.

Accepted inputs: ``edges`` and ``new_edges`` are one-dimensional sequences of
finite reals (``common.validate.finite_values``); ``counts`` and
``new_counts`` are one-dimensional sequences of finite reals >= 0
(``non_negative_values``). Python and NumPy integers and floats, NumPy arrays
and pandas Series are accepted. Booleans, NaN, infinity, None, complex, text,
masked entries, timedelta and datetime values are refused. Scalars are checked
with ``finite``, ``positive`` or ``non_negative`` from the same module.

Legacy workbook defects corrected here (issue #7830): ``F(e_n) = 1`` exactly
(the workbook returned 0 at the top edge, giving a negative last count); every
bin enters the damage sums (the workbook skipped the first); the top of the
support is the last original edge.
"""

from __future__ import annotations

import bisect
import math
from collections.abc import Sequence
from fractions import Fraction

from digitalmodel.common.validate import finite, finite_values, non_negative, non_negative_values, positive
from digitalmodel.fatigue.sn_curve_algebra import segment_cycles, two_slope_knee

__all__ = [
    "cumulative_fraction",
    "rebin_to_edges",
    "edges_for_counts",
    "histogram_damage",
    "fit_representative_factor",
]


# Relative match of two cumulative fractions: each decimal count is stored to
# within 2**-53 relative, so an exact sum of such counts and the quotient of
# two sums are each within 2 * 2**-53 of the intended value, and two fractions
# meant to be equal differ by at most 4 * 2**-53. Twice that is allowed.
_MATCH_EPS = 8 * 2.0**-53


def _values(name: str, values: object, check) -> list[float]:
    """A one-dimensional sequence checked by ``check`` from common.validate."""
    array = check(name, values)
    if array.ndim != 1:
        raise ValueError(f"{name} must be one-dimensional, got shape {array.shape}")
    return array.tolist()


def _histogram(edges: Sequence[float], counts: Sequence[float]) -> tuple[list[float], list[float]]:
    edges = _values("edges", edges, finite_values)
    counts = _values("counts", counts, non_negative_values)
    if len(counts) < 1 or len(edges) != len(counts) + 1:
        raise ValueError(
            f"edges must have one more entry than counts, got {len(edges)} and {len(counts)}"
        )
    if any(hi <= lo for lo, hi in zip(edges[:-1], edges[1:])):
        raise ValueError("edges must be strictly ascending")
    if sum(counts) <= 0.0:
        raise ValueError("counts must hold at least one cycle")
    return edges, counts


def _cumulative(counts: list[float]) -> list[float]:
    cum = [0.0]
    for n in counts:
        cum.append(cum[-1] + n)
    return cum


def _exact_cumulative(values: list[float]) -> list[Fraction]:
    cum = [Fraction(0)]
    for v in values:
        cum.append(cum[-1] + Fraction(v))
    return cum


def _fraction(x: float, edges: list[float], cum: list[float]) -> float:
    if x <= edges[0]:
        return 0.0
    if x >= edges[-1]:
        return 1.0  # includes x == e_n (workbook defect 1)
    i = bisect.bisect_right(edges, x) - 1
    lo, hi = edges[i], edges[i + 1]
    return (cum[i] + (cum[i + 1] - cum[i]) * (x - lo) / (hi - lo)) / cum[-1]


def cumulative_fraction(x: float, edges: Sequence[float], counts: Sequence[float]) -> float:
    """Cumulative fraction of cycles at or below ``x``, linear within each bin."""
    edges, counts = _histogram(edges, counts)
    return _fraction(finite("x", x), edges, _cumulative(counts))


def rebin_to_edges(
    edges: Sequence[float], counts: Sequence[float], new_edges: Sequence[float]
) -> tuple[list[float], list[float]]:
    """Counts on ``new_edges``; returns ``(edges_used, new_counts)``.

    ``new_edges`` must be ascending and start at the original lower edge. If
    they end below the original top edge, a closing bin ``[e'_last, e_n]`` is
    appended to the returned edges. ``sum(new_counts)`` equals the original
    total.
    """
    edges, counts = _histogram(edges, counts)
    new = _values("new_edges", new_edges, finite_values)
    if len(new) < 2 or any(hi <= lo for lo, hi in zip(new[:-1], new[1:])):
        raise ValueError("new_edges must hold two or more strictly ascending values")
    if new[0] != edges[0]:
        raise ValueError(f"new_edges must start at the original lower edge {edges[0]}, got {new[0]}")
    if new[-1] < edges[-1]:
        new.append(edges[-1])
    cum = _cumulative(counts)
    total = cum[-1]
    fractions = [_fraction(e, edges, cum) for e in new]
    return new, [total * (b - a) for a, b in zip(fractions[:-1], fractions[1:])]


def edges_for_counts(
    edges: Sequence[float], counts: Sequence[float], new_counts: Sequence[float]
) -> list[float]:
    """Edges whose bins hold ``new_counts`` under the original distribution.

    The new counts are used as given; their cumulative fractions
    ``q_j = sum(n'_0..n'_j) / sum(n')`` locate the upper edges by the inverse
    of :func:`cumulative_fraction`. A positive count ends at the first edge
    reaching its fraction. Zero counts divide the empty interval at that
    fraction equally and are refused if there is no such interval. The
    cumulative sums are exact rationals, and two fractions within a relative
    ``8 * 2**-53`` are treated as equal, so decimal counts at any scale reach
    the same edges.
    """
    edges, counts = _histogram(edges, counts)
    new_counts = _values("new_counts", new_counts, non_negative_values)
    if not new_counts or sum(new_counts) <= 0.0:
        raise ValueError("new_counts must hold at least one cycle")
    # Exact rational prefix sums: a float running sum drifts by a few ulps and
    # can push a fraction that equals a plateau past the empty interval.
    cum = _exact_cumulative(counts)
    fractions = [c / cum[-1] for c in cum]
    requested = _exact_cumulative(new_counts)
    result = [edges[0]]
    for j, n in enumerate(new_counts, 1):
        q = requested[j] / requested[-1]
        # Counts given as decimals are not exact binary values, so a fraction
        # within _MATCH_EPS (relative) of an original fraction is that fraction.
        tol = q * _MATCH_EPS
        i = bisect.bisect_left(fractions, q - tol)
        hit = fractions[i] - q <= tol
        if n == 0:
            end = bisect.bisect_right(fractions, fractions[i]) - 1
            if not hit or end == i:
                raise ValueError("new_counts: zero count requires an empty interval")
            remaining = bisect.bisect_right(requested, requested[j]) - j
            edge = result[-1] + (edges[end] - result[-1]) / remaining
        elif hit:
            edge = edges[i]
        else:
            ratio = float((q - fractions[i - 1]) / (fractions[i] - fractions[i - 1]))
            edge = edges[i - 1] + ratio * (edges[i] - edges[i - 1])
        if edge <= result[-1]:
            raise ValueError("new_counts cannot produce strictly ascending edges")
        result.append(edge)
    return result


def _curve(curve: Sequence[float]) -> tuple[float, float, float | None, float | None, float]:
    if len(curve) not in (2, 4):
        raise ValueError("curve must be (log_a1, m1) or (log_a1, m1, log_a2, m2)")
    log_a1, m1 = finite("log_a1", curve[0]), positive("m1", curve[1])
    if len(curve) == 2:
        return log_a1, m1, None, None, 0.0
    log_a2, m2 = finite("log_a2", curve[2]), positive("m2", curve[3])
    if m2 == m1:
        return log_a1, m1, None, None, 0.0
    _, s0 = two_slope_knee(log_a1, m1, log_a2, m2)
    return log_a1, m1, log_a2, m2, s0


def histogram_damage(
    edges: Sequence[float],
    counts: Sequence[float],
    k: float,
    curve: Sequence[float],
    scf: float = 1.0,
    thickness_factor: float = 1.0,
    damage_factor: float = 1.0,
) -> float:
    """Miner damage ``damage_factor * sum(n_j / N_j)`` of a stress-range histogram.

    Each bin's stress range (MPa) is ``scf * thickness_factor * (lower + k *
    width)``. ``N_j`` is on the first segment for ``S_j >= S0`` (the knee
    stress) and on the second below it. A zero stress or a zero count adds
    nothing.
    """
    edges, counts = _histogram(edges, counts)
    if edges[0] < 0:
        raise ValueError("stress range edges must be nonnegative")
    k = non_negative("k", k)
    scf = positive("scf", scf)
    thickness_factor = positive("thickness_factor", thickness_factor)
    damage_factor = positive("damage_factor", damage_factor)
    if k > 1.0:
        raise ValueError(f"k must be in [0, 1], got {k}")
    log_a1, m1, log_a2, m2, s0 = _curve(curve)
    factor = scf * thickness_factor
    damage = 0.0
    for lo, hi, n in zip(edges[:-1], edges[1:], counts):
        stress = factor * (lo + k * (hi - lo))
        if n <= 0.0 or stress <= 0.0:
            continue
        if log_a2 is None or stress >= s0:
            damage += n / segment_cycles(log_a1, m1, stress)
        else:
            damage += n / segment_cycles(log_a2, m2, stress)
    return damage_factor * damage


def fit_representative_factor(
    edges: Sequence[float],
    counts: Sequence[float],
    target_damage: float,
    curve: Sequence[float],
    scf: float = 1.0,
    thickness_factor: float = 1.0,
    damage_factor: float = 1.0,
    tol: float = 1e-12,
) -> float:
    """The ``k`` in [0, 1] at which :func:`histogram_damage` equals ``target_damage``.

    Raises ``ValueError`` if the target lies outside the damage at ``k = 0``
    and ``k = 1``. For a damage-preserving re-bin, pass the damage of the
    original histogram at its ``k0`` as the target.
    """
    target_damage = non_negative("target_damage", target_damage)
    tol = positive("tol", tol)

    def damage(k: float) -> float:
        return histogram_damage(edges, counts, k, curve, scf, thickness_factor, damage_factor)

    d_lo, d_hi = damage(0.0), damage(1.0)
    if not d_lo <= target_damage <= d_hi:
        raise ValueError(
            f"target_damage {target_damage} is outside the damage range "
            f"[{d_lo}, {d_hi}] for k in [0, 1]"
        )
    if target_damage == d_lo:
        return 0.0
    lo, hi = 0.0, 1.0
    while hi - lo > tol:
        mid = 0.5 * (lo + hi)
        if damage(mid) < target_damage:
            lo = mid
        else:
            hi = mid
    k = 0.5 * (lo + hi)
    return k if math.isfinite(k) else lo
