"""Trawl-board pull-over force on a pipeline (issue 7833).

Maximum horizontal pull-over force from a trawl board dragged across a pipe
on, or spanning above, the seabed. Scope: the trawl-board pull-over force
only; vertical force, pull-over duration, clump weights and beam trawls are
not covered.

Method (SI: m, kg, s, N), as ported from a legacy design-exercise workbook:

1. Non-dimensional height ``H_bar = (H_sp + OD/2 + delta) / B``
2. Warp line stiffness ``k_w = k_w0 / L_w`` [N/m]
3. Pull-over coefficient ``C_F = a (1 - exp(-b H_bar))``
4. Maximum horizontal pull-over force ``F_p = C_F V sqrt(m_t k_w)`` [N]

Symbols: ``V`` trawl velocity [m/s]; ``m_t`` steel mass of the trawl board
[kg]; ``L_w`` warp line length [m], supplied by the caller (typically a
multiple of water depth); ``OD`` total pipe outer diameter including coating
[m]; ``B`` half the trawl board height [m]; ``H_sp`` span height, the gap
between the seabed and the pipe bottom [m] (0 for a pipe on the seabed).

Defaults ``k_w0 = 3.5e7`` N, ``delta = 0.2`` m, ``a = 8.0`` and ``b = 0.8``
are the workbook's values. Pass other values for another board type taken
from the published text.

Reference: DNV-RP-F111 "Interference between trawl gear and pipelines"
(October 2010 edition; first issued 2006), section on pull-over loads for
trawl boards. Unconfirmed: the clause and equation numbers, the edition basis
and the board type to which the default coefficients apply have not been
checked against the standard. No text of the standard is reproduced.

The result is a characteristic load; no load factor or code check is applied.
"""

from __future__ import annotations

import math
from dataclasses import dataclass

__all__ = ["TrawlPullover", "trawl_board_pullover"]

#: Workbook default warp stiffness constant [N]; k_w = K_W0 / L_w.
K_W0 = 3.5e7
#: Workbook default clearance term [m] in H_bar.
DELTA = 0.2
#: Workbook default pull-over coefficient parameters, C_F = a (1 - exp(-b H_bar)).
A_COEFF = 8.0
B_COEFF = 0.8


@dataclass(frozen=True)
class TrawlPullover:
    """Trawl-board pull-over result (SI)."""

    H_bar: float  #: non-dimensional height [-]
    k_w: float  #: warp line stiffness [N/m]
    C_F: float  #: pull-over coefficient [-]
    F_p: float  #: maximum horizontal pull-over force [N]


def _finite(name: str, value: float) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)) or not math.isfinite(value):
        raise ValueError(f"{name} must be a finite number, got {value!r}")
    return float(value)


def _positive(name: str, value: float) -> float:
    v = _finite(name, value)
    if v <= 0.0:
        raise ValueError(f"{name} must be > 0, got {value!r}")
    return v


def trawl_board_pullover(
    V: float,
    m_t: float,
    L_w: float,
    OD: float,
    B: float,
    H_sp: float = 0.0,
    *,
    k_w0: float = K_W0,
    delta: float = DELTA,
    a: float = A_COEFF,
    b: float = B_COEFF,
) -> TrawlPullover:
    """Maximum horizontal trawl-board pull-over force on a pipe.

    Args:
        V: trawl velocity [m/s], > 0.
        m_t: steel mass of the trawl board [kg], > 0.
        L_w: warp line length [m], > 0.
        OD: total pipe outer diameter including coating [m], > 0.
        B: half the trawl board height [m], > 0.
        H_sp: gap between the seabed and the pipe bottom [m], >= 0.
        k_w0: warp stiffness constant [N], > 0 (workbook default 3.5e7).
        delta: clearance term [m], finite (workbook default 0.2).
        a: C_F amplitude [-], finite (workbook default 8.0).
        b: C_F decay rate [-], finite (workbook default 0.8).

    Returns:
        TrawlPullover with ``H_bar``, ``k_w`` [N/m], ``C_F`` and ``F_p`` [N].

    Raises:
        ValueError: naming the argument, for a non-finite input, a
            non-positive ``V``, ``m_t``, ``L_w``, ``OD``, ``B`` or ``k_w0``,
            or a negative ``H_sp``. Inputs are not clipped.

    Reference: DNV-RP-F111 (October 2010), trawl-board pull-over loads;
    clause, equation numbers and coefficient basis unconfirmed (see module
    docstring).
    """
    v = _positive("V", V)
    mass = _positive("m_t", m_t)
    warp = _positive("L_w", L_w)
    od = _positive("OD", OD)
    half_h = _positive("B", B)
    gap = _finite("H_sp", H_sp)
    if gap < 0.0:
        raise ValueError(f"H_sp must be >= 0, got {H_sp!r}")
    k0 = _positive("k_w0", k_w0)
    d = _finite("delta", delta)
    ca = _finite("a", a)
    cb = _finite("b", b)

    h_bar = (gap + od / 2.0 + d) / half_h
    k_w = k0 / warp
    c_f = ca * (1.0 - math.exp(-cb * h_bar))
    f_p = c_f * v * math.sqrt(mass * k_w)
    return TrawlPullover(H_bar=h_bar, k_w=k_w, C_F=c_f, F_p=f_p)
