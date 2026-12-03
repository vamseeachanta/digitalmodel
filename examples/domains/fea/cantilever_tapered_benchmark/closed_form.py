"""Closed-form comparator for the N1 cantilever: Euler-Bernoulli beam, unit-load integration of M/EI.

Member: circular tube, constant bore d, outside diameter tapering linearly from D0 at the fixed base (x = 0)
to D1 at the free tip (x = L); lateral tip load P.

  I(x)  = pi (D(x)^4 - d^4) / 64,   D(x) = D0 - (D0 - D1) x / L,   M(x) = P (L - x)
  delta = integral_0^L M(x) m(x) / (E I(x)) dx,  with the unit-load moment m(x) = (L - x)
        = (P / E) integral_0^L (L - x)^2 / I(x) dx
Substitute D for x:  L - x = L (D - D1) / (D0 - D1),  dx = -L dD / (D0 - D1)
  delta = 64 P L^3 / (pi E (D0 - D1)^3) * J,   J = integral_{D1}^{D0} (D - D1)^2 / (D^4 - d^4) dD
Partial fractions, 1/(D^4 - d^4) = [1/(D^2 - d^2) - 1/(D^2 + d^2)] / (2 d^2), give J = F(D0) - F(D1) with
  F(D) = (1/(4d)) (1 + D1^2/d^2) ln((D - d)/(D + d))
       + (1/(2d)) (1 - D1^2/d^2) atan(D/d)
       - (D1/(2 d^2)) ln((D^2 - d^2)/(D^2 + d^2))
Uniform limit (D0 = D1): delta = P L^3 / (3 E I).
Outer-fibre bending stress: sigma(x) = M(x) (D(x)/2) / I(x).
"""
import math


def inertia(D, d):
    return math.pi * (D**4 - d**4) / 64.0


def F(D, D1, d):
    return ((1 + D1**2 / d**2) / (4 * d) * math.log((D - d) / (D + d))
            + (1 - D1**2 / d**2) / (2 * d) * math.atan(D / d)
            - D1 / (2 * d**2) * math.log((D**2 - d**2) / (D**2 + d**2)))


def tip_deflection(P, E, L, D0, D1, d):
    if abs(D0 - D1) < 1e-12:
        return P * L**3 / (3 * E * inertia(D1, d))
    J = F(D0, D1, d) - F(D1, D1, d)
    return 64 * P * L**3 / (math.pi * E * (D0 - D1)**3) * J


def tip_deflection_numeric(P, E, L, D0, D1, d, n=200000):
    """Composite Simpson on the x-integral, used only to check the algebra of tip_deflection."""
    h = L / n
    f = lambda x: (L - x)**2 / inertia(D0 - (D0 - D1) * x / L, d)
    s = f(0) + f(L) + sum((4 if k % 2 else 2) * f(k * h) for k in range(1, n))
    return P / E * s * h / 3


def stress(P, L, D0, D1, d, x):
    D = D0 - (D0 - D1) * x / L
    return P * (L - x) * (D / 2) / inertia(D, d)


def first_frequency_uniform(E, rho, L, D, d, beta=1.875104068711961):
    A = math.pi * (D**2 - d**2) / 4
    return beta**2 / (2 * math.pi) * math.sqrt(E * inertia(D, d) / (rho * A * L**4))


if __name__ == "__main__":
    P, E, L, d = 10e3, 207e9, 6.0, 0.2477
    for D0 in (0.2731, 0.2731 + 1e-6, 0.3239, 0.3556):
        a = tip_deflection(P, E, L, D0, 0.2731, d)
        b = tip_deflection_numeric(P, E, L, D0, 0.2731, d)
        print(f"D0={D0:.7f} closed={a:.9e} simpson={b:.9e} rel={(a-b)/b:.2e}")
    print("f1 uniform", first_frequency_uniform(E, 7850, L, 0.2731, d))
