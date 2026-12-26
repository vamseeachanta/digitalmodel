"""Natural-gas pseudo-critical properties, z factor and viscosity (#7824).

Pure functions in US field units:

* temperature in degrees Fahrenheit (``T_F``) or Rankine (``T_R = T_F + 460``),
  as each argument name states; no function converts silently;
* pressure in psia, viscosity in cp, density in lbm/ft3;
* every ``log`` below is base 10, every ``ln``/``exp`` natural.

Methods (references unconfirmed against the original editions):

* sour/inert pseudo-criticals: form given in Ahmed (1989), *Hydrocarbon Phase
  Behavior*, and Guo, Lyons and Ghalambor (2007), *Petroleum Production
  Engineering*, ch. 2;
* sweet-gas pseudo-criticals: Standing (1977);
* linear pseudo-criticals for compressor sizing: source unconfirmed, see
  ``pseudo_critical_linear``;
* z factor: Hall and Yarborough (1973), *Oil & Gas Journal*, 18 June 1973;
  Brill and Beggs (1974), *Two-Phase Flow in Pipes*;
* viscosity: Carr, Kobayashi and Burrows (1954), *Trans. AIME* 201, with the
  Dempsey (1965) polynomial fit.

This is a port of legacy workbooks with two corrections: the workbook's
Hall-Yarborough sheet computed ``Tpr`` as ``(T_R + 460)/Ppc``; here
``Tpr = T_R/Tpc``. The workbook's Brill-Beggs sheet added 32 to a temperature
already in degrees F; here nothing is added.
"""

from __future__ import annotations

import math

__all__ = [
    "brill_beggs_coefficients",
    "gas_density_lbm_ft3",
    "gas_viscosity_ckb",
    "gas_viscosity_one_atm",
    "pseudo_critical_linear",
    "pseudo_critical_sour",
    "pseudo_critical_standing",
    "z_brill_beggs",
    "z_hall_yarborough",
]

# Dempsey (1965) fit coefficients a0..a15 of ln(mu_g*Tpr/mu1) in Tpr^i * Ppr^j.
_CKB_A = (
    -2.462, 2.97, -0.2862, 0.008054,
    2.808, -3.498, 0.3603, -0.01044,
    -0.7933, 1.396, -0.1491, 0.00441,
    0.08393, -0.1864, 0.02033, -0.0006095,
)  # fmt: skip


def _positive(name: str, value: float) -> None:
    if not value > 0.0:
        raise ValueError(f"{name} must be positive, got {value!r}")


def _fraction(name: str, value: float) -> None:
    if not 0.0 <= value <= 1.0:
        raise ValueError(f"{name} must be a mole fraction in [0, 1], got {value!r}")


def _check_gas(sg: float, y_n2: float, y_co2: float, y_h2s: float) -> None:
    _positive("sg", sg)
    _fraction("y_n2", y_n2)
    _fraction("y_co2", y_co2)
    _fraction("y_h2s", y_h2s)
    if math.fsum((y_n2, y_co2, y_h2s)) > 1.0:
        raise ValueError("combined nonhydrocarbon mole fractions exceed unity")


def _reduced(
    T_R: float, p_psia: float, Tpc_R: float, Ppc_psia: float
) -> tuple[float, float]:
    _positive("T_R", T_R)
    _positive("p_psia", p_psia)
    _positive("Tpc_R", Tpc_R)
    _positive("Ppc_psia", Ppc_psia)
    return T_R / Tpc_R, p_psia / Ppc_psia


def pseudo_critical_sour(
    sg: float, y_n2: float = 0.0, y_co2: float = 0.0, y_h2s: float = 0.0
) -> tuple[float, float]:
    """Pseudo-critical temperature [degR] and pressure [psia] of a sour or inert gas.

    ``sg`` is gas specific gravity (air = 1); ``y_*`` are mole fractions.
    """
    _check_gas(sg, y_n2, y_co2, y_h2s)
    tpc = 326.0 + 315.7 * (sg - 0.5) - 240.0 * y_n2 - 83.3 * y_co2 + 133.3 * y_h2s
    ppc = 678.0 - 50.0 * (sg - 0.5) - 206.7 * y_n2 + 440.0 * y_co2 + 606.7 * y_h2s
    return tpc, ppc


def pseudo_critical_standing(sg: float) -> tuple[float, float]:
    """Standing sweet-gas pseudo-critical temperature [degR] and pressure [psia]."""
    _positive("sg", sg)
    tpc = 168.0 + 325.0 * sg - 12.5 * sg**2
    ppc = 677.0 + 15.0 * sg - 37.5 * sg**2
    return tpc, ppc


def pseudo_critical_linear(sg: float) -> tuple[float, float]:
    """Linear pseudo-critical pair used by the compressor sheets (#7837).

    ``Tpc = 169 + 314*sg`` [degR], ``Ppc = 708.75 - 57.5*sg`` [psia]. The legacy
    sheet's formula reads 57.7 while its own label reads 57.5; 57.5 is used.
    Source unconfirmed; cited to Guo, Lyons and Ghalambor (2007).
    """
    _positive("sg", sg)
    return 169.0 + 314.0 * sg, 708.75 - 57.5 * sg


def z_hall_yarborough(
    T_R: float,
    p_psia: float,
    Tpc_R: float,
    Ppc_psia: float,
    tol: float = 1e-12,
    max_iter: int = 100,
) -> tuple[float, float]:
    """Hall-Yarborough z factor and reduced density ``Y``.

    ``T_R`` in degR, ``p_psia`` in psia. Solves
    ``F(Y) = -A*Ppr + (Y + Y^2 + Y^3 - Y^4)/(1 - Y)^3 - B*Y^2 + C*Y^D = 0``
    for ``Y`` in (0, 1) by Newton from ``Y0 = A*Ppr`` (z = 1), with bisection
    when a Newton step leaves the bracket. Returns ``(z, Y)`` with
    ``z = A*Ppr/Y``. Raises ``ValueError`` if no root is found.
    """
    tpr, ppr = _reduced(T_R, p_psia, Tpc_R, Ppc_psia)
    t = 1.0 / tpr
    a = 0.06125 * t * math.exp(-1.2 * (1.0 - t) ** 2)
    b = t * (14.76 - 9.76 * t + 4.58 * t**2)
    c = t * (90.7 - 242.2 * t + 42.4 * t**2)
    d = 2.18 + 2.82 * t
    apr = a * ppr

    def f(y: float) -> float:
        return -apr + (y + y**2 + y**3 - y**4) / (1.0 - y) ** 3 - b * y**2 + c * y**d

    def df(y: float) -> float:
        return (
            (1.0 + 4.0 * y + 4.0 * y**2 - 4.0 * y**3 + y**4) / (1.0 - y) ** 4
            - 2.0 * b * y
            + c * d * y ** (d - 1.0)
        )

    lo, hi = 0.0, 1.0 - 1e-12  # f(0) = -A*Ppr < 0; f -> +inf as Y -> 1
    y = min(max(apr, 1e-12), 0.5)
    for _ in range(max_iter):
        fy = f(y)
        if abs(fy) < tol:
            return apr / y, y
        if fy < 0.0:
            lo = y
        else:
            hi = y
        slope = df(y)
        y_new = y - fy / slope if slope != 0.0 else -1.0
        if not lo < y_new < hi:
            y_new = 0.5 * (lo + hi)
        y = y_new
    raise ValueError(
        f"Hall-Yarborough root did not converge in {max_iter} iterations "
        f"(Tpr={tpr:.6g}, Ppr={ppr:.6g})"
    )


def brill_beggs_coefficients(
    Tpr: float, Ppr: float
) -> tuple[float, float, float, float]:
    """Brill-Beggs intermediates ``A, B, C, D`` (base-10 logs). Screened at 1.1 <= Tpr <= 2.0."""
    # Restrict the screen to the gas range, away from the near-critical pole.
    if not 1.1 <= Tpr <= 2.0:
        raise ValueError(f"Tpr must be in [1.1, 2.0] for Brill-Beggs, got {Tpr!r}")
    _positive("Ppr", Ppr)
    a = 1.39 * (Tpr - 0.92) ** 0.5 - 0.36 * Tpr - 0.101
    b = (
        (0.62 - 0.23 * Tpr) * Ppr
        + (0.066 / (Tpr - 0.86) - 0.037) * Ppr**2
        + 0.32 * Ppr**6 / 10.0 ** (9.0 * (Tpr - 1.0))
    )
    c = 0.132 - 0.32 * math.log10(Tpr)
    d = 10.0 ** (0.3106 - 0.49 * Tpr + 0.1824 * Tpr**2)
    return a, b, c, d


def z_brill_beggs(T_R: float, p_psia: float, Tpc_R: float, Ppc_psia: float) -> float:
    """Brill-Beggs z factor, ``z = A + (1 - A)*exp(-B) + C*Ppr^D``.

    ``T_R`` in degR, ``p_psia`` in psia. Raises ``ValueError`` outside the screened Tpr range or for nonpositive z.
    """
    tpr, ppr = _reduced(T_R, p_psia, Tpc_R, Ppc_psia)
    a, b, c, d = brill_beggs_coefficients(tpr, ppr)
    z = a + (1.0 - a) * math.exp(-b) + c * ppr**d
    if not math.isfinite(z) or z <= 0:
        raise ValueError("Brill-Beggs z must be finite and positive")
    return z


def gas_density_lbm_ft3(sg: float, p_psia: float, z: float, T_R: float) -> float:
    """Gas density [lbm/ft3], ``2.7*sg*p/(z*T_R)`` with p in psia and T_R in degR."""
    _positive("sg", sg)
    _positive("p_psia", p_psia)
    _positive("z", z)
    _positive("T_R", T_R)
    return 2.7 * sg * p_psia / (z * T_R)


def gas_viscosity_one_atm(
    T_F: float, sg: float, y_n2: float = 0.0, y_co2: float = 0.0, y_h2s: float = 0.0
) -> tuple[float, float]:
    """One-atmosphere gas viscosity [cp], uncorrected and with non-hydrocarbon corrections.

    ``T_F`` in degF; logs base 10.
    """
    _check_gas(sg, y_n2, y_co2, y_h2s)
    _positive("T_R", T_F + 460.0)
    log_sg = math.log10(sg)
    mu1 = (1.709e-5 - 2.062e-6 * sg) * T_F + 8.188e-3 - 6.15e-3 * log_sg
    corr = (
        y_n2 * (8.48e-3 * log_sg + 9.59e-3)
        + y_co2 * (9.08e-3 * log_sg + 6.24e-3)
        + y_h2s * (8.49e-3 * log_sg + 3.73e-3)
    )
    return mu1, mu1 + corr


def gas_viscosity_ckb(
    T_F: float,
    p_psia: float,
    sg: float,
    y_n2: float,
    y_co2: float,
    y_h2s: float,
    Tpc_R: float,
    Ppc_psia: float,
) -> float:
    """Carr-Kobayashi-Burrows gas viscosity [cp] (Dempsey fit).

    ``T_F`` in degF (``Tpr`` uses ``T_F + 460``), ``p_psia`` in psia.
    ``mu_g = (mu1/Tpr) * exp(sum a_{4i+j} Tpr^i Ppr^j)``.
    """
    _, mu1 = gas_viscosity_one_atm(T_F, sg, y_n2, y_co2, y_h2s)
    tpr, ppr = _reduced(T_F + 460.0, p_psia, Tpc_R, Ppc_psia)
    total = sum(_CKB_A[4 * i + j] * tpr**i * ppr**j for i in range(4) for j in range(4))
    return mu1 / tpr * math.exp(total)
