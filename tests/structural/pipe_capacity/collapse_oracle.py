"""API TR 5C3 collapse at SMYS 80,000 psi, for tests only (#4634).

Written from the hand-check pack on issue #4634, not from the production code.
The regime limits and coefficients are the pack's values, rounded as printed here.
"""

SMYS = 80_000.0
ELASTIC = 46.95e6
A, B, C = 3.070754816, 0.0667202, 1955.277168
F, G = 1.997535032241, 0.043401686179
X_YIELD, X_PLASTIC, X_TRANSITION = 13.3848, 22.4713, 31.0162


def collapse_psi(x):
    """Collapse pressure (psi) at x = D/t."""
    if x <= X_YIELD:
        return 2 * SMYS * (x - 1) / x**2
    if x <= X_PLASTIC:
        return SMYS * (A / x - B) - C
    if x <= X_TRANSITION:
        return SMYS * (F / x - G)
    return ELASTIC / (x * (x - 1) ** 2)


def exact_wall(od, p_o):
    """Wall (in) whose collapse pressure equals p_o, by bisection on D/t."""
    lo, hi = 2.0, 1000.0
    for _ in range(300):
        mid = (lo + hi) / 2
        lo, hi = (mid, hi) if collapse_psi(mid) > p_o else (lo, mid)
    return od / ((lo + hi) / 2)
