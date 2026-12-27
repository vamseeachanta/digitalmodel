"""Distribution of the keel-block reaction along the blocked length (#5868).

The hull is taken as rigid and the blocks as equally stiff, so the block
load q(x) is linear along the keel (moment balance, the same statics as the
bearing pressure under an eccentric footing). With the reaction P at LCG x_p
and the blocks from x_a to x_f (length l, centre c, eccentricity
e = x_p - c):

- if |e| <= l/6, every block bears and q runs from P/l (1 - 6e/l) at the aft
  end to P/l (1 + 6e/l) at the forward end;
- if |e| > l/6, the far end lifts clear; with a the distance from x_p to the
  nearer block end, the bearing length is 3a and q falls from 2P/(3a) at that
  end to zero.

An |e| within rel 1e-9 of l/6 counts as on the edge (full contact, zero at
one end). Results are in tonnes and tonnes per metre, x from the dock's aft
end, as in ``floating_dock_bending``.

Accepted domain: block ends finite reals with x_a < x_f; P finite and
positive; x_p finite and strictly between the block ends (an LCG on an end
would need an infinite peak). ``uniform_strips`` takes a whole count n >= 1.
Booleans, None, NaN, infinity, text, complex and time values are refused
(``digitalmodel.common.validate``).

Not covered: hull flexibility (a hogged or sagged ship loads the blocks
unevenly at any LCG), block crushing, side blocks, the trimmed landing
before the critical instant, and any allowable block pressure, which comes
from the dock's operating manual and is a caller input.
"""

from __future__ import annotations

import math
from dataclasses import dataclass

from digitalmodel.common.validate import finite, positive

__all__ = ["KeelBlockLoad", "keel_block_load", "uniform_strips"]


@dataclass(frozen=True)
class KeelBlockLoad:
    reaction_t: float
    eccentricity_m: float      # reaction LCG less the centre of the blocks
    full_contact: bool
    contact_aft_m: float
    contact_fwd_m: float
    q_aft_t_per_m: float       # at contact_aft_m
    q_fwd_t_per_m: float       # at contact_fwd_m
    peak_t_per_m: float

    def q_at(self, x_m: object) -> float:
        """Block load (t/m) at ``x_m``; zero off the bearing length."""
        x = finite("x_m", x_m)
        a, f = self.contact_aft_m, self.contact_fwd_m
        if not a <= x <= f:
            return 0.0
        return self.q_aft_t_per_m + (self.q_fwd_t_per_m - self.q_aft_t_per_m) * (x - a) / (f - a)


def keel_block_load(
    block_aft_m: object, block_fwd_m: object, reaction_t: object, reaction_lcg_m: object,
) -> KeelBlockLoad:
    """Linear keel-block load of a rigid hull on equally stiff blocks (see module doc)."""
    xa = finite("block_aft_m", block_aft_m)
    xf = finite("block_fwd_m", block_fwd_m)
    if not xa < xf:
        raise ValueError(f"block_aft_m must be less than block_fwd_m, got {xa} and {xf}")
    p = positive("reaction_t", reaction_t)
    xp = finite("reaction_lcg_m", reaction_lcg_m)
    if not xa < xp < xf:
        raise ValueError(
            f"reaction_lcg_m must lie strictly between the block ends {xa} and {xf} m, got {xp}")
    length = xf - xa
    e = xp - (xa + xf) / 2.0
    if math.isclose(abs(e), length / 6.0, rel_tol=1e-9):
        e = math.copysign(length / 6.0, e)
    if abs(e) <= length / 6.0:
        q_aft = p / length * (1.0 - 6.0 * e / length)
        q_fwd = p / length * (1.0 + 6.0 * e / length)
        return KeelBlockLoad(p, e, True, xa, xf, q_aft, q_fwd, max(q_aft, q_fwd))
    if e > 0.0:
        a = xf - xp
        peak = 2.0 * p / (3.0 * a)
        return KeelBlockLoad(p, e, False, xf - 3.0 * a, xf, 0.0, peak, peak)
    a = xp - xa
    peak = 2.0 * p / (3.0 * a)
    return KeelBlockLoad(p, e, False, xa, xa + 3.0 * a, peak, 0.0, peak)


def uniform_strips(load: KeelBlockLoad, n: object) -> list[tuple[float, float, float]]:
    """Split the bearing length into n equal uniform loads for ``floating_dock_bending``.

    Each strip carries the exact integral of q over it, so the strips sum to P.
    Each strip's mass sits at its midpoint, not its centroid, so the strips'
    LCG lies aft of the true LCG by s * l_c * h^2 / (12 P), with s the slope of
    q, l_c the bearing length and h = l_c / n. Choose n for the bias wanted.
    """
    if not isinstance(load, KeelBlockLoad):
        raise TypeError(f"load must be a KeelBlockLoad, got {load!r}")
    count = positive("n", n)
    if not count.is_integer():
        raise ValueError(f"n must be a whole number, got {n!r}")
    count = int(count)
    a, f = load.contact_aft_m, load.contact_fwd_m
    h = (f - a) / count
    strips = []
    for i in range(count):
        lo = a + i * h
        hi = f if i == count - 1 else a + (i + 1) * h
        strips.append((lo, hi, (load.q_at(lo) + load.q_at(hi)) / 2.0 * (hi - lo)))
    return strips
