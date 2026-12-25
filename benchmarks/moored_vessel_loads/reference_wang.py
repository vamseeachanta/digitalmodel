"""Independent reference values for the Wang (1975) passing-ship cases.

Evaluates the double integrals of Varyani, Krishnankutty & Vantorre,
MARSIM'03, Eqs. (2.4)-(2.9) (Wang's slender-body forces, deep water and
method of images) by nested adaptive quadrature (scipy.integrate.quad) of
the raw integrands, with parabolic sectional areas, Eqs. (2.13)-(2.14):

    S_i(x) = A_i (1 - (2 x / L_i)^2),   S_i'(x) = -8 A_i x / L_i^2

    X = rho U^2 / (2 pi) sum_n  int S1'(x1) int S2'(x2) R / (R^2 + eta_n^2)^1.5
    Y = rho U^2 eta / pi sum_n  int S1'(x1) int S2'(x2)   / (R^2 + eta_n^2)^1.5
    N = rho U^2 eta / pi sum_n  int (x1 S1' + S1) int S2' / (R^2 + eta_n^2)^1.5

with R = x2 - x1 + xi and eta_n^2 = eta^2 + 4 n^2 h^2 (n = 0 only in deep
water). It shares no code with digitalmodel: no closed-form inner
antiderivative and no Gauss-Legendre rule. Run it to reproduce the expected
values written in cases.yaml::

    python benchmarks/moored_vessel_loads/reference_wang.py
"""

from __future__ import annotations

import math

from scipy.integrate import quad

_OPTS = dict(epsabs=0.0, epsrel=1e-11, limit=400)


def _inner(x1, xi, eta2, l2, a2, surge):
    def f(x2):
        r = x2 - x1 + xi
        ds2 = -8.0 * a2 * x2 / l2**2
        return ds2 * (r if surge else 1.0) / (r * r + eta2) ** 1.5

    return quad(f, -l2 / 2, l2 / 2, **_OPTS)[0]


def _double(xi, eta2, l1, a1, l2, a2, which):
    def g(x1):
        ds1 = -8.0 * a1 * x1 / l1**2
        if which == "yaw":
            weight = x1 * ds1 + a1 * (1.0 - (2.0 * x1 / l1) ** 2)
        else:
            weight = ds1
        return weight * _inner(x1, xi, eta2, l2, a2, which == "surge")

    return quad(g, -l1 / 2, l1 / 2, **_OPTS)[0]


def wang_reference(xi, eta, l1, a1, l2, a2, u, rho, depth=None, n_images=10):
    """(surge, sway, yaw) on the moored ship, MARSIM'03 Eqs. (2.4)-(2.9)."""
    ns = [0] if depth is None else range(-n_images, n_images + 1)
    x = y = m = 0.0
    for n in ns:
        eta2 = eta * eta + (0.0 if depth is None else 4.0 * n * n * depth * depth)
        x += _double(xi, eta2, l1, a1, l2, a2, "surge")
        y += _double(xi, eta2, l1, a1, l2, a2, "sway")
        m += _double(xi, eta2, l1, a1, l2, a2, "yaw")
    q = rho * u * u
    return q * x / (2 * math.pi), q * eta * y / math.pi, q * eta * m / math.pi


if __name__ == "__main__":
    import sys

    import yaml
    from pathlib import Path

    cases = yaml.safe_load((Path(__file__).with_name("cases.yaml")).read_text())["cases"]
    for case in cases:
        ref = case.get("wang_reference")
        if not ref:
            continue
        out = wang_reference(**ref)
        print(case["id"], " ".join(f"{v:.10e}" for v in out))
    sys.exit(0)
