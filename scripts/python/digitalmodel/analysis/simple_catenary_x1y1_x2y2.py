from pathlib import Path

import numpy as np
from scipy.optimize import brentq


def catenary(x, a, x0, vertex_y):
    """Evaluate the catenary with vertex (x0, vertex_y) and shape parameter a."""
    # cosh(u) - 1 = 2*sinh(u/2)**2 retains the rise for shallow curves.
    return vertex_y + 2 * a * np.sinh((np.asarray(x) - x0) / (2 * a))**2


def solve_catenary(x1, y1, x2, y2, *, sag=None):
    """Return (a, x0, vertex_y) for a vertex between the supports.

    Sag is the vertical drop from the lower support to the vertex.
    """
    if sag is None or not np.isfinite(sag) or sag <= 0:
        raise ValueError("A finite positive sag below the lower support is required")
    if not np.all(np.isfinite([x1, y1, x2, y2])) or x1 == x2:
        raise ValueError("Supports require finite coordinates and a nonzero horizontal span")
    if x1 > x2:
        x1, y1, x2, y2 = x2, y2, x1, y1

    span = x2 - x1
    lower_y = min(y1, y2)
    vertex_y = lower_y - sag
    rises = np.array([y1 - lower_y, y2 - lower_y]) + sag

    def distances(a):
        # Invert rise = 2*a*sinh(distance/(2*a))**2 on either side of the vertex.
        return 2 * a * np.arcsinh(np.sqrt(rises / (2 * a)))

    def span_error(a):
        return distances(a).sum() - span if a > 0 else -span

    upper = float(span)
    while span_error(upper) < 0:
        upper *= 2
    a = brentq(span_error, 0, upper, xtol=np.finfo(float).tiny)
    x0 = x1 + distances(a)[0]
    if not np.allclose(catenary([x1, x2], a, x0, 0), rises, rtol=1e-8, atol=0):
        raise ValueError("Solved catenary misses a support")
    # Scale endpoint tolerance to the geometry, rather than the elevation datum.
    tolerance = 1e-8 * max(span, float(rises.max()))
    endpoints = catenary([x1, x2], a, x0, vertex_y)
    achieved_sag = lower_y - catenary(x0, a, x0, vertex_y)
    if (not np.all(np.isfinite(endpoints))
            or np.any(np.abs(endpoints - [y1, y2]) > tolerance)
            or not np.isclose(achieved_sag, sag, rtol=1e-8, atol=0)):
        raise ValueError("Requested supports and sag are not representable")
    return a, x0, vertex_y


if __name__ == "__main__":
    import matplotlib.pyplot as plt

    x1, y1 = -5, 10
    x2, y2 = 5, 10
    a_solution, x0, vertex_y = solve_catenary(x1, y1, x2, y2, sag=2)
    x = np.linspace(x1, x2, 500)
    y = catenary(x, a_solution, x0, vertex_y)

    plt.figure(figsize=(8, 6))
    plt.plot(x, y, label=f'Catenary (a={a_solution:.2f})', color='blue')
    plt.scatter([x1, x2], [y1, y2], color='red', label='Endpoints (x1, y1) and (x2, y2)')
    plt.title('Catenary Curve with Specified Endpoints')
    plt.xlabel('x')
    plt.ylabel('y')
    plt.axhline(0, color='black', linewidth=0.8, linestyle='--')
    plt.axvline(0, color='black', linewidth=0.8, linestyle='--')
    plt.grid(color='gray', linestyle='--', linewidth=0.5)
    plt.legend()
    plt.savefig(Path(__file__).with_suffix('.png'))
