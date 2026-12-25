"""API RP 1632 — Cathodic Protection of Underground Petroleum Storage Tanks
and Piping Systems (3rd Edition, 1996).

Implements galvanic anode CP design for underground steel structures
including protection criteria, Dwight resistance, current demand,
anode sizing, and life calculations.
"""

from __future__ import annotations

import math

from digitalmodel.cathodic_protection import _kernels as kernel
from digitalmodel.cathodic_protection.reference_electrodes import (
    ReferenceElectrode, convert_potential,
)
from digitalmodel.common.limits import within_limit
from digitalmodel.common import validate as _v

# ---------------------------------------------------------------------------
# Protection criteria (API RP 1632 §4.2)
# ---------------------------------------------------------------------------
PROTECTION_POTENTIAL_CSE: float = -0.850  # V vs CSE (§4.2.1)
POLARIZATION_SHIFT_MIN: float = 0.100  # V minimum polarization shift (§4.2.2)

# ---------------------------------------------------------------------------
# Anode open-circuit potentials vs CSE (§6.3)
# ---------------------------------------------------------------------------
ANODE_OC_POTENTIAL: dict[str, float] = {
    "zinc": -1.10,  # ASTM B418
    "magnesium_h1": -1.55,  # H-1 alloy
    "aluminum": -1.10,  # seawater reference
}

# ---------------------------------------------------------------------------
# Electrochemical capacity [A-h/kg] (§6.4)
# ---------------------------------------------------------------------------
ANODE_CAPACITY: dict[str, float] = {
    "zinc": 780.0,  # ASTM B418 Type II
    # H-1 alloy: 2200 A-h/kg theoretical x ~50 % practical efficiency
    # = 1100 A-h/kg. The commonly quoted "500" is A-h/lb (500 / 0.4536
    # = 1102 A-h/kg); it was previously stored here as if per kg (issue #2209).
    "magnesium_h1": 1100.0,
    "aluminum": 2000.0,  # theoretical
}

# ---------------------------------------------------------------------------
# Typical current density for underground steel [mA/m²] (§5)
# ---------------------------------------------------------------------------
CURRENT_DENSITY_BARE: float = 21.5  # midpoint of 10.76–32.3 mA/m²
CURRENT_DENSITY_COATED: float = 0.3  # well-coated


def anode_driving_voltage(anode_type: str) -> float:
    """Driving voltage between anode and protected structure (§6.3).

    E_drive = |E_anode_oc - E_protected|

    Parameters
    ----------
    anode_type : str
        Key into ANODE_OC_POTENTIAL (e.g. "zinc", "magnesium_h1").

    Returns
    -------
    float
        Driving voltage magnitude [V].
    """
    e_anode = ANODE_OC_POTENTIAL[anode_type]
    return abs(e_anode - PROTECTION_POTENTIAL_CSE)


def anode_resistance_vertical_rod(rho: float, L: float, d: float) -> float:
    """Dwight equation for a vertical rod anode (§6.3).

    R_a = (rho / (2 * pi * L)) * (ln(8*L/d) - 1)

    Parameters
    ----------
    rho : float
        Soil resistivity [ohm-m].
    L : float
        Anode length [m].
    d : float
        Anode diameter [m].

    Returns
    -------
    float
        Anode-to-electrolyte resistance [ohm].
    """
    _v.positive("rho", rho)
    return (rho / (2.0 * math.pi * L)) * (math.log(8.0 * L / d) - 1.0)


def current_demand(surface_area_m2: float, current_density_mA_m2: float) -> float:
    """Total protection current required (§5).

    I = surface_area * current_density

    Parameters
    ----------
    surface_area_m2 : float
        Bare or effective surface area to protect [m²].
    current_density_mA_m2 : float
        Design current density [mA/m²].

    Returns
    -------
    float
        Required current [A].
    """
    _v.non_negative("surface_area_m2", surface_area_m2)
    _v.non_negative("current_density_mA_m2", current_density_mA_m2)
    return surface_area_m2 * current_density_mA_m2 / 1000.0


def current_per_anode(
    anode_type: str, rho: float, L: float, d: float
) -> float:
    """Current output per single anode (§6.3).

    Assumes electrolyte resistance R_e approx R_a for a single remote anode:
    I_a = E_drive / (2 * R_a)

    Parameters
    ----------
    anode_type : str
        Anode material key.
    rho : float
        Soil resistivity [ohm-m].
    L : float
        Anode length [m].
    d : float
        Anode diameter [m].

    Returns
    -------
    float
        Output current per anode [A].
    """
    _v.positive("rho", rho)
    e_drive = anode_driving_voltage(anode_type)
    r_a = anode_resistance_vertical_rod(rho, L, d)
    return e_drive / (2.0 * r_a)


def number_of_anodes(
    surface_area_m2: float,
    current_density_mA_m2: float,
    anode_type: str,
    rho: float,
    L: float,
    d: float,
) -> int:
    """Number of anodes to meet protection current demand (§6.3).

    N = ceil(I_demand / I_per_anode)

    The ceiling is the kernel's (``_kernels.anodes_for_current``), so an
    exact multiple adds no anode (#7229 after-merge read).

    Parameters
    ----------
    surface_area_m2 : float
        Area to protect [m²], finite and >= 0.
    current_density_mA_m2 : float
        Design current density [mA/m²], finite and >= 0.
    anode_type : str
        Anode material key, exactly one of ``ANODE_OC_POTENTIAL``.
    rho : float
        Soil resistivity [ohm-m], finite and > 0.
    L : float
        Anode length [m], finite and > 0.
    d : float
        Anode diameter [m], finite and > 0, with ``8 L / d > e`` so that the
        Dwight resistance is positive.

    The numeric inputs are Python or NumPy real scalars (``common.validate``):
    booleans, NaN, infinity, None, masked, complex, text, timedelta and
    datetime values are refused.

    Returns
    -------
    int
        Required number of anodes (rounded up); 0 for zero demand.

    Raises
    ------
    TypeError
        If a numeric input is not a real scalar or ``anode_type`` is not text.
    ValueError
        If an input is outside the domain above.
    """
    area = _v.non_negative("surface_area_m2", surface_area_m2)
    density = _v.non_negative("current_density_mA_m2", current_density_mA_m2)
    if not isinstance(anode_type, str):
        raise TypeError(f"anode_type must be text, got {anode_type!r}")
    if anode_type not in ANODE_OC_POTENTIAL:
        raise ValueError(
            f"anode_type must be one of {sorted(ANODE_OC_POTENTIAL)}, got {anode_type!r}"
        )
    resistivity = _v.positive("rho", rho)
    length = _v.positive("L", L)
    diameter = _v.positive("d", d)
    if not anode_resistance_vertical_rod(resistivity, length, diameter) > 0.0:
        raise ValueError(
            f"8 L / d must exceed e for a positive Dwight resistance, got "
            f"8 * {length:g} / {diameter:g} = {8.0 * length / diameter:g}"
        )
    i_demand = current_demand(area, density)
    i_anode = current_per_anode(anode_type, resistivity, length, diameter)
    return kernel.anodes_for_current(i_demand, i_anode)


def anode_life_years(
    W_anode_kg: float, anode_type: str, I_per_anode_A: float
) -> float:
    """Estimated anode service life (§6.4).

    Life = (W * E_capacity) / (I * 8760)

    Parameters
    ----------
    W_anode_kg : float
        Anode mass [kg].
    anode_type : str
        Anode material key.
    I_per_anode_A : float
        Current drawn from the anode [A].

    Returns
    -------
    float
        Anode life [years].
    """
    _v.positive("W_anode_kg", W_anode_kg)
    _v.positive("I_per_anode_A", I_per_anode_A)
    capacity = ANODE_CAPACITY[anode_type]
    return (W_anode_kg * capacity) / (I_per_anode_A * 8760.0)


def check_protection_potential(
    measured_potential_V_CSE: float, *,
    reference_electrode: ReferenceElectrode | str = "CSE",
    zinc_potential_she_V: float | None = None,
) -> dict:
    """Evaluate measured potential against API RP 1632 §4.2 criteria.

    Protection is adequate when the measured (instant-off) potential is
    equal to or more negative than -0.850 V vs CSE.

    Parameters
    ----------
    measured_potential_V_CSE : float
        Measured structure-to-electrolyte potential [V]. The legacy parameter
        name is retained; reference_electrode specifies its actual basis.

    Returns
    -------
    dict
        {"pass": bool, "potential": float, "criterion": float}
    """
    criterion = convert_potential(
        PROTECTION_POTENTIAL_CSE, "CSE", reference_electrode,
        zinc_potential_she_V=zinc_potential_she_V,
    )
    if not math.isfinite(measured_potential_V_CSE):
        raise ValueError("measured potential must be finite volts")
    is_protected = within_limit(measured_potential_V_CSE, criterion)
    return {
        "pass": is_protected,
        "potential": measured_potential_V_CSE,
        "criterion": criterion,
        "reference_electrode": ReferenceElectrode(reference_electrode).value,
    }
