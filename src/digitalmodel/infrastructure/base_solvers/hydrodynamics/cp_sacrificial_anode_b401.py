"""
Sacrificial anode design calculations per DNV-RP-B401.

Standalone functions operating on a simple I_c-based interface — suitable for
both offshore fixed platforms and pipelines. Each function validates its inputs
and raises ValueError with a descriptive message for non-physical values.

Reference: DNV-RP-B401 (all editions share the same core sizing equations)

Functions
---------
net_anode_mass          — m_net = I_c * T * 8760 / (u * epsilon)
gross_anode_mass        — handling mass = net alloy mass + insert mass
anode_count             — N = ceil(required net alloy / net alloy per anode)
anode_resistance_flush  — long or short flush-mounted resistance (Table 10-7)
anode_resistance_bracelet — Modified: R = 0.315 * rho / sqrt(A)
driving_voltage         — E_drive = E_c - E_a
anode_current_output    — I_a = (E_c - E_a) / R_a
"""

import math

from digitalmodel.cathodic_protection import _kernels as kernel


# ---------------------------------------------------------------------------
# Internal validation helpers
# ---------------------------------------------------------------------------

def _positive(value, name):
    """Raise ValueError if value is not strictly positive."""
    if not math.isfinite(value) or value <= 0.0:
        raise ValueError(
            f"{name} must be finite and > 0, got {value}"
        )


def _unit_interval(value, name):
    """Raise ValueError if value is not in the range (0, 1]."""
    if not math.isfinite(value) or value <= 0.0 or value > 1.0:
        raise ValueError(
            f"{name} must be in (0, 1.0], got {value}"
        )


# ---------------------------------------------------------------------------
# Public API
# ---------------------------------------------------------------------------

def net_anode_mass(*, I_c, T, u, epsilon):
    """Calculate net anode mass required.

    DNV-RP-B401 formula:
        m_net = I_c * T * 8760 / (u * epsilon)

    Parameters
    ----------
    I_c : float
        Protective current demand in amperes (A).  Must be > 0.
    T : float
        Design life in years.  Must be > 0.
    u : float
        Utilization factor (dimensionless), typically 0.8.  Must be in (0, 1].
    epsilon : float
        Electrochemical capacity of the anode material in A·h/kg.
        Typical values: ~780 for zinc, ~2000 for aluminium alloy.
        Must be > 0.

    Returns
    -------
    float
        Required net alloy mass in kg, including the utilisation allowance.
    """
    _positive(I_c, "I_c")
    _positive(T, "T")
    _unit_interval(u, "u")
    _positive(epsilon, "epsilon")
    return I_c * T * 8760.0 / (u * epsilon)


def gross_anode_mass(*, m_net, m_insert):
    """Return the handling mass [kg] of the net alloy and its actual insert.

    Both masses must refer to the same anode or group of anodes. Specify
    zero insert mass for an anode without an insert (B401 Sec. 7.7).
    """
    _positive(m_net, "m_net")
    if not math.isfinite(m_insert) or m_insert < 0:
        raise ValueError(f"m_insert must be finite and >= 0, got {m_insert}")
    return m_net + m_insert


def anode_count(*, m_net, m_anode):
    """Return the number of anodes required to supply the net alloy mass.

    ``m_net`` is the required net alloy mass from B401 Sec. 7.7.1, Eq. (2).
    ``m_anode`` is the net alloy mass of one anode. Both are in kg.
    """
    _positive(m_net, "m_net")
    _positive(m_anode, "m_anode")
    return math.ceil(m_net / m_anode)


def _is_long_flush(L, width_m, thickness_m):
    """Classify a flush anode using both Table 10-7 validity ratios."""
    _positive(L, "L")
    _positive(width_m, "width_m")
    _positive(thickness_m, "thickness_m")
    return L >= kernel.FLUSH_LENGTH_RATIO * max(width_m, thickness_m)


def anode_resistance_flush(*, rho, L, width_m, thickness_m, exposed_area_m2=None):
    """Flush-mounted anode resistance [ohm] per DNV-RP-B401 Table 10-7.

    Length, width and thickness are in metres. For a short flush anode,
    supply its exposed area in square metres. Resistivity is in ohm-metres.
    """
    if _is_long_flush(L, width_m, thickness_m):
        return kernel.long_flush(rho, L, width_m, thickness_m)
    if exposed_area_m2 is None:
        raise ValueError("A short flush anode requires exposed_area_m2")
    return kernel.short_flush_or_bracelet(rho, exposed_area_m2)


def anode_resistance_bracelet(*, rho, A):
    """Bracelet resistance [ohm] from resistivity [ohm-m] and exposed area [m²]."""
    _positive(A, "A")
    return kernel.short_flush_or_bracelet(rho, A)


def driving_voltage(*, E_c, E_a):
    """Calculate electrochemical driving voltage.

    Formula:
        E_drive = E_c - E_a

    where E_c is the structure protection potential and E_a is the anode
    open-circuit (equilibrium) potential.  The anode must be more negative
    than the structure for galvanic protection to occur.

    Parameters
    ----------
    E_c : float
        Protective (cathodic) potential of the structure in volts (V vs SCE).
        Typical value: -0.80 V for carbon steel in seawater.
    E_a : float
        Anode open-circuit potential in V vs SCE.
        Typical values: -1.05 V (Al-Zn-In alloy), -1.00 V (Zn).

    Returns
    -------
    float
        Driving voltage in volts (always > 0 for valid inputs).

    Raises
    ------
    ValueError
        If E_a >= E_c (zero or reversed driving voltage — no cathodic protection).
    """
    dV = E_c - E_a
    if dV <= 0.0:
        raise ValueError(
            f"Non-positive driving voltage {dV:.6f} V "
            f"(E_c={E_c}, E_a={E_a}). "
            "Anode potential E_a must be more negative than structure potential E_c."
        )
    return dV


def anode_current_output(*, E_c, E_a, R_a):
    """Calculate current output per anode (Ohm's law for the galvanic circuit).

    Formula:
        I_a = (E_c - E_a) / R_a

    Parameters
    ----------
    E_c : float
        Structure protection potential in V vs SCE.
    E_a : float
        Anode open-circuit potential in V vs SCE.  Must be more negative than E_c.
    R_a : float
        Anode resistance in ohms.  Must be > 0.

    Returns
    -------
    float
        Current output per anode in amperes (A).

    Raises
    ------
    ValueError
        If R_a <= 0, or if driving voltage is non-positive (E_a >= E_c).
    """
    if R_a <= 0.0:
        raise ValueError(f"R_a must be > 0, got {R_a}")
    dV = driving_voltage(E_c=E_c, E_a=E_a)
    return dV / R_a
