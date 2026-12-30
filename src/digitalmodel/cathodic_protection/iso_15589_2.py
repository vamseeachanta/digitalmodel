"""ISO 15589-2 — Cathodic Protection of Pipeline Systems —
Part 2: Offshore Pipelines (2004).

Galvanic anode CP design for offshore/subsea pipelines: temperature-
dependent current density, coating breakdown, pipeline current demand,
anode resistance, and mass requirement. The formulas are evaluated by
:mod:`digitalmodel.cathodic_protection._kernels`, so the demand, mass and
resistance agree with the DNV-RP-B401 module for the same inputs
(issue #2211).
"""

from __future__ import annotations

import math

from digitalmodel.cathodic_protection import _kernels as kernel
from digitalmodel.cathodic_protection.reference_electrodes import (
    ReferenceElectrode, convert_potential,
)
from digitalmodel.common.limits import within_limit

# ---------------------------------------------------------------------------
# Protection potentials, carbon steel: ISO 15589-2:2004 Table 1 (potential
# criteria, 6.2.2). -0.80 V aerobic, -0.90 V anaerobic environment, -1.10 V
# most negative limit (#4276 U1). Table 1 gives the limits against SCE and
# its note treats Ag/AgCl/seawater as equivalent (seawater about 30 ohm cm),
# so both electrodes take the table values unchanged. Other electrodes are
# converted from Ag/AgCl/seawater with the generic nominal offsets (#4276 r4).
# ---------------------------------------------------------------------------
PROTECTION_POTENTIAL_AGAGCL: float = -0.800  # V vs Ag/AgCl
PROTECTION_POTENTIAL_MIN: float = -0.800  # V vs Ag/AgCl, aerobic
PROTECTION_POTENTIAL_MIN_ANAEROBIC: float = -0.900  # V vs Ag/AgCl, anaerobic
PROTECTION_POTENTIAL_MAX: float = -1.100  # V — avoid H2 embrittlement
# Electrodes on which Table 1 applies as printed (standard-specific
# equivalence, kept apart from the generic electrode conversion).
TABLE_1_ELECTRODES: frozenset[ReferenceElectrode] = frozenset(
    {ReferenceElectrode.SCE, ReferenceElectrode.AG_AGCL_SEAWATER}
)

# ---------------------------------------------------------------------------
# Al-Zn-In anode properties
# ---------------------------------------------------------------------------
ANODE_CC_POTENTIAL_ALZNI: float = -1.050  # V vs Ag/AgCl, closed-circuit (operating)
# Former name; the value is the closed-circuit potential, not open-circuit.
ANODE_OC_POTENTIAL_ALZNI: float = ANODE_CC_POTENTIAL_ALZNI
# Aluminium anode in seawater to 30 degC: 2500 A-h/kg, ISO 15589-2:2004
# Table 4. Table 3 holds coating breakdown factors. The former 2000 A-h/kg was
# cited to Table 3 and is not the 2004 value (#4276 U1).
ANODE_CAPACITY_ALZNI: float = 2500.0  # A-h/kg
# Utilisation factor, ISO 15589-2:2004 7.4: at least 0.80 for bracelet anodes
# and 0.90 for sled anodes. The default is the sled value, as the module's
# anode resistance is the long slender stand-off form.
ANODE_UTILIZATION_BRACELET: float = 0.80
ANODE_UTILIZATION_SLED: float = 0.90
ANODE_UTILIZATION_FACTOR: float = ANODE_UTILIZATION_SLED  # u_f

# ---------------------------------------------------------------------------
# Current density [mA/m²]. Not ISO 15589-2:2004 values (#4276 U1): Table 1
# holds potential criteria, not current densities. The 2004 edition does not
# use an initial current density for coated pipe (6.4, note 2). Its Fig. 2
# gives the mean density for exposed pipe by seawater temperature (about 85
# mA/m² at 10 degC on the upper curve). The final density may equal the mean;
# note 2 allows a higher final value for storm exposure. The
# 150/200/100/130 values below have no established source in this
# repository; they are kept so that existing results do not move silently.
# ---------------------------------------------------------------------------
IC_WARM: float = 150.0  # initial, >15 degC
IC_COLD: float = 200.0  # initial, <7 degC
IM: float = 100.0  # mean
IF: float = 130.0  # final

_MA_PER_A: float = 1000.0


def initial_current_density(T_seawater_C: float) -> float:
    """Temperature-interpolated initial current density, module basis.

    Not an ISO 15589-2:2004 rule: the 2004 edition uses no initial current
    density for coated pipe (6.4, note 2), and its Table 1 holds potential
    criteria (#4276 U1). The 150/200 mA/m² end values have no established
    source in this repository.

    ic = 150 + (200 - 150) * max(0, (15 - T) / (15 - 7))
    Clamped: ic = IC_WARM for T >= 15, ic = IC_COLD for T <= 7.

    Parameters
    ----------
    T_seawater_C : float
        Seawater temperature [deg C].

    Returns
    -------
    float
        Initial current density [mA/m²].
    """
    if T_seawater_C >= 15.0:
        return IC_WARM
    if T_seawater_C <= 7.0:
        return IC_COLD
    return IC_WARM + (IC_COLD - IC_WARM) * (15.0 - T_seawater_C) / (15.0 - 7.0)


def coating_breakdown_factor(
    fc_i: float, fc_f: float, t_years: float, T_design_years: float
) -> float:
    """Coating breakdown factor at time t (ISO 15589-2:2004 6.5).

    fc(t) = fc_i + (fc_f - fc_i) * (t / T_design)

    The linear kernel ``a + b t`` with ``a = fc_i`` and
    ``b = (fc_f - fc_i) / T_design``.

    Parameters
    ----------
    fc_i : float
        Initial breakdown factor (e.g. 0.10 for FBE/3LPE).
    fc_f : float
        Final breakdown factor (e.g. 0.30); must not be below ``fc_i``.
    t_years : float
        Elapsed time [years].
    T_design_years : float
        Design life [years].

    Returns
    -------
    float
        Coating breakdown factor at time t (dimensionless).
    """
    for name, fraction in (("fc_i", fc_i), ("fc_f", fc_f)):
        if isinstance(fraction, bool) or not 0 <= fraction <= 1:
            raise ValueError(f"{name} must be a fraction in [0, 1]")
    if T_design_years <= 0.0:
        raise ValueError(f"T_design_years must be positive, got {T_design_years!r}")
    if fc_f < fc_i:
        raise ValueError(f"fc_f must not be below fc_i (fc_i={fc_i!r}, fc_f={fc_f!r})")
    return kernel.coating_breakdown_linear(fc_i, (fc_f - fc_i) / T_design_years, t_years)


def pipeline_current_demand(
    D: float, L: float, fc: float, ic_mA_m2: float
) -> float:
    """Current demand for a coated pipeline section.

    I_c = pi * D * L * fc * ic

    Parameters
    ----------
    D : float
        Pipeline outer diameter [m].
    L : float
        Pipeline length to protect [m].
    fc : float
        Coating breakdown factor (dimensionless).
    ic_mA_m2 : float
        Design current density [mA/m²].

    Returns
    -------
    float
        Protection current demand [A].
    """
    for name, dimension in (("D", D), ("L", L)):
        if isinstance(dimension, bool) or not math.isfinite(dimension) or dimension <= 0:
            raise ValueError(f"{name} must be finite and positive")
    return kernel.current_demand(math.pi * D * L, ic_mA_m2 / _MA_PER_A, fc)


def anode_resistance(rho: float, L_a: float, r_a: float) -> float:
    """Slender stand-off anode resistance (Annex A).

    Long slender stand-off (L_a >= 4 r_a):
        R_a = (rho / (2 * pi * L_a)) * (ln(4 * L_a / r_a) - 1)
    Short slender stand-off (L_a < 4 r_a): the corresponding short formula.

    This is the DNV-RP-B401 Table 10-7 form that ISO 15589-2 Annex A also
    gives; the earlier ``ln(2 L / r) - 0.5`` expression was in neither
    standard (review 2026-09-24, issue #2211).

    Parameters
    ----------
    rho : float
        Seawater resistivity [ohm-m].
    L_a : float
        Anode length [m].
    r_a : float
        Anode equivalent radius [m].

    Returns
    -------
    float
        Anode-to-electrolyte resistance [ohm].
    """
    return kernel.slender_standoff(rho, L_a, r_a)


def anode_output_current(
    R_a: float,
    E_anode_V: float = ANODE_CC_POTENTIAL_ALZNI,
    E_struct_V: float = PROTECTION_POTENTIAL_AGAGCL,
) -> float:
    """Anode output current.

    I_a = (E_struct - E_anode) / R_a

    Parameters
    ----------
    R_a : float
        Anode-to-electrolyte resistance [ohm].
    E_anode_V : float
        Anode closed-circuit (operating) potential [V vs Ag/AgCl]. An
        open-circuit value overstates the driving voltage and the current.
    E_struct_V : float
        Structure design protection potential [V vs Ag/AgCl].

    Returns
    -------
    float
        Protective anode output current [A].

    Raises
    ------
    ValueError
        If the anode potential is equal to or more positive than the
        structure protection potential, or if the driving voltage or
        resistance is not positive and finite.
    """
    driving_voltage = E_struct_V - E_anode_V
    if driving_voltage <= 0.0:
        raise ValueError(
            "Anode potential must be more negative than the structure protection "
            f"potential (E_anode_V={E_anode_V!r}, E_struct_V={E_struct_V!r})"
        )
    return kernel.anode_current_output(driving_voltage, R_a)


def anode_mass_requirement(
    I_mean_A: float,
    T_design_years: float,
    E_capacity: float = ANODE_CAPACITY_ALZNI,
    u_f: float = ANODE_UTILIZATION_FACTOR,
) -> float:
    """Total anode mass requirement.

    Defaults: capacity 2500 A-h/kg (ISO 15589-2:2004 Table 4, aluminium,
    seawater to 30 degC) and utilisation 0.90 (7.4, sled anode). Pass
    ``u_f=ANODE_UTILIZATION_BRACELET`` (0.80) for bracelet anodes.

    M_a = (I_mean * T_design * 8760) / (E_capacity * u_f)

    Parameters
    ----------
    I_mean_A : float
        Mean current demand over design life [A].
    T_design_years : float
        Design life [years].
    E_capacity : float
        Electrochemical capacity [A-h/kg].
    u_f : float
        Anode utilization factor (dimensionless).

    Returns
    -------
    float
        Required anode mass [kg].
    """
    return kernel.anode_mass(I_mean_A, T_design_years, E_capacity, u_f)


def check_protection_potential(
    measured_V_AgAgCl: float, *,
    reference_electrode: ReferenceElectrode | str = "Ag/AgCl/seawater",
    zinc_potential_she_V: float | None = None,
    anaerobic: bool = False,
) -> dict:
    """Evaluate measured potential against ISO 15589-2:2004 Table 1 criteria.

    Protection is adequate when the potential is between -0.800 V
    (-0.900 V in an anaerobic environment) and -1.100 V. Potentials more
    negative than -1.100 V risk hydrogen embrittlement. These are the Table 1
    limits for carbon steel against SCE, which the table treats as equivalent
    to Ag/AgCl/seawater (seawater about 30 ohm cm); both electrodes take them
    unchanged. Other electrodes are converted from Ag/AgCl/seawater with the
    generic nominal offsets of :mod:`reference_electrodes`.

    Parameters
    ----------
    measured_V_AgAgCl : float
        Measured potential [V]. The legacy parameter name is retained;
        reference_electrode supplies its actual basis (default seawater).
    anaerobic : bool
        Use the anaerobic criterion -0.900 V instead of -0.800 V.

    Returns
    -------
    dict
        {"pass": bool, "potential": float, "criterion_min": float,
         "criterion_max": float}
    """
    if not isinstance(anaerobic, bool):
        raise ValueError("anaerobic must be boolean")
    minimum = PROTECTION_POTENTIAL_MIN_ANAEROBIC if anaerobic else PROTECTION_POTENTIAL_MIN
    if ReferenceElectrode(reference_electrode) in TABLE_1_ELECTRODES:
        criterion_min, criterion_max = minimum, PROTECTION_POTENTIAL_MAX
    else:
        options = {"zinc_potential_she_V": zinc_potential_she_V}
        criterion_min = convert_potential(
            minimum, "Ag/AgCl/seawater", reference_electrode, **options,
        )
        criterion_max = convert_potential(
            PROTECTION_POTENTIAL_MAX, "Ag/AgCl/seawater", reference_electrode, **options,
        )
    if isinstance(measured_V_AgAgCl, bool) or not math.isfinite(measured_V_AgAgCl):
        raise ValueError("measured potential must be finite volts")
    is_protected = within_limit(criterion_max, measured_V_AgAgCl) and within_limit(
        measured_V_AgAgCl, criterion_min
    )
    return {
        "pass": is_protected,
        "potential": measured_V_AgAgCl,
        "criterion_min": criterion_min,
        "criterion_max": criterion_max,
        "reference_electrode": ReferenceElectrode(reference_electrode).value,
    }
