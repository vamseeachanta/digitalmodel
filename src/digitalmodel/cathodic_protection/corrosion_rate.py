"""Corrosion rate prediction models.

Implements industry-standard corrosion rate prediction including:
- de Waard-Milliams CO2 corrosion model
- NORSOK M-506 rev. 2 CO2 corrosion model (Tables 1 and 2)
- H2S corrosion / sour service assessment
- Galvanic corrosion by mixed-potential theory (provisional, issue #2247)
- Pitting rate estimation

References
----------
- de Waard, C. & Milliams, D.E. "Carbonic Acid Corrosion of Steel",
  Corrosion, Vol. 31, No. 5, 1975
- NORSOK M-506 (2005) "CO2 Corrosion Rate Calculation Model"
- NACE MR0175 / ISO 15156 "Materials for Use in H2S-Containing Environments"
- DNV-RP-B101 "Corrosion Protection of Floating Production and Storage Units"
- Dunn, D.S. & Cragnolino, G.A. "An Analysis of Galvanic Coupling Effects on
  the Performance of High-Level Nuclear Waste Container Materials",
  CNWRA 97-010, US NRC, 1997 (mixed-potential galvanic model)
"""

from __future__ import annotations

import math

from typing import Optional

from pydantic import BaseModel, Field, model_validator
from scipy.optimize import brentq

from digitalmodel.cathodic_protection._experimental import require_experimental
from digitalmodel.common import validate as _v


class CO2CorrosionInput(BaseModel):
    """Input for CO2 corrosion rate prediction."""

    # Finite and above absolute zero: the model divides by T + 273.15, so
    # NaN gave a NaN rate, -273.15 a ZeroDivisionError and colder values a
    # huge rate (issue #6052).
    temperature_c: float = Field(
        ...,
        gt=-273.15,
        allow_inf_nan=False,
        description="Temperature [°C]",
    )
    co2_partial_pressure_bar: float = Field(
        ..., gt=0, description="CO2 partial pressure [bar]"
    )
    total_pressure_bar: Optional[float] = Field(
        default=None,
        gt=0,
        allow_inf_nan=False,
        description=(
            "Total system pressure [bar] for the CO2 fugacity coefficient; "
            "None uses CO2 partial pressure directly (a = 1)"
        ),
    )
    ph: float = Field(default=4.5, ge=0, le=14, description="pH of solution")
    flow_velocity_m_s: float = Field(
        default=1.0, ge=0, description="Flow velocity [m/s]"
    )
    pipe_diameter_m: float = Field(
        default=0.2, gt=0, description="Pipe inner diameter [m]"
    )

    @model_validator(mode="after")
    def _total_not_below_partial(self) -> "CO2CorrosionInput":
        if (
            self.total_pressure_bar is not None
            and self.total_pressure_bar < self.co2_partial_pressure_bar
        ):
            raise ValueError("total_pressure_bar must be >= co2_partial_pressure_bar")
        return self


class CO2CorrosionResult(BaseModel):
    """Result of CO2 corrosion rate prediction."""

    corrosion_rate_mm_yr: float = Field(
        ..., description="Predicted corrosion rate [mm/year]"
    )
    model_used: str = Field(..., description="Corrosion model name")
    temperature_c: float = Field(..., description="Temperature [°C]")
    co2_pressure_bar: Optional[float] = Field(
        ...,
        description=(
            "CO2 partial pressure [bar]; None when the model takes fugacity "
            "and the partial pressure is not known (NORSOK M-506)"
        ),
    )
    co2_fugacity_bar: Optional[float] = Field(
        default=None,
        description="CO2 fugacity used by the model [bar]; None if the model takes partial pressure",
    )
    fugacity_correction: Optional[float] = Field(
        default=1.0,
        description="CO2 fugacity correction factor; None when not known (NORSOK M-506)",
    )


# Faraday penetration-rate factors [mm/yr per mA/m²].
#
# Derivation (issue #2209 — the previous hard-coded values were 10x too high):
#     rate [mm/yr per mA/m²]
#       = (M / (z * F)) [g/C]          mass per coulomb
#       * 1e-3 [A/m² per mA/m²]        one milliampere per square metre
#       * SECONDS_PER_YEAR [s/yr]
#       / (rho * 1e3) [g/m³]           density, kg/m³ -> g/m³
#       * 1e3 [mm/m]
#       = M * SECONDS_PER_YEAR * 1e-3 / (z * F * rho)
#
#   Fe : M = 55.85 g/mol, z = 2, rho = 7870 kg/m³ -> 0.0011605
#   Al : M = 26.98,       z = 3, rho = 2700       -> 0.0010894
#   Cu : M = 63.55,       z = 2, rho = 8960       -> 0.0011599
#   Zn : M = 65.38,       z = 2, rho = 7140       -> 0.0014975
#   Cast iron is treated as Fe here (this module does not carry a separate
#   cast-iron density; with rho = 7200 the factor would be 0.0012685).
FARADAY_C_PER_MOL: float = 96485.33212
SECONDS_PER_YEAR: float = 3.15576e7  # Julian year, 365.25 d


def faraday_rate_factor(molar_mass_g_mol: float, valence: int, density_kg_m3: float) -> float:
    """Penetration rate [mm/yr] produced by 1 mA/m² of anodic current (Faraday).

    Parameters
    ----------
    molar_mass_g_mol : float
        Atomic/molar mass M [g/mol].
    valence : int
        Electrons per dissolved atom z.
    density_kg_m3 : float
        Metal density rho [kg/m³].

    Returns
    -------
    float
        Rate factor [mm/yr per mA/m²].
    """
    _v.positive("molar_mass_g_mol", molar_mass_g_mol)
    _v.positive("valence", valence)
    _v.positive("density_kg_m3", density_kg_m3)
    return (
        molar_mass_g_mol
        * SECONDS_PER_YEAR
        * 1e-3
        / (valence * FARADAY_C_PER_MOL * density_kg_m3)
    )


CORROSION_RATE_FACTOR: dict[str, float] = {
    "carbon_steel": faraday_rate_factor(55.85, 2, 7870.0),  # 0.0011605
    "cast_iron": faraday_rate_factor(55.85, 2, 7870.0),  # as Fe (see note above)
    "aluminum_alloy": faraday_rate_factor(26.98, 3, 2700.0),  # 0.0010894
    "copper": faraday_rate_factor(63.55, 2, 8960.0),  # 0.0011599
    "zinc": faraday_rate_factor(65.38, 2, 7140.0),  # 0.0014975
}


def de_waard_milliams_co2(
    input_params: CO2CorrosionInput,
) -> CO2CorrosionResult:
    """Predict CO2 corrosion rate using the de Waard-Milliams model (1975).

    The base corrosion rate is:
        log10(V_cor) = 5.8 - 1710/(T+273) + 0.67*log10(pCO2)

    where V_cor is in mm/year, T in °C, and pCO2 in bar.

    A pH correction factor is applied for pH > 4:
        f_pH = 10^(0.32 * (pH - 4))

    When ``total_pressure_bar`` is given, pCO2 is replaced by the fugacity
    fCO2 = a * pCO2, with the continuous coefficient of de Waard, Lotz &
    Milliams (Corrosion 47(12), 1991):
        log10(a) = P * (0.0031 - 1.4 / T[K])
    Omitting total pressure uses CO2 partial pressure directly (a = 1).
    The existing pH adjustment still applies above pH 4. For T below about
    178 °C, a < 1, so omitting P gives the higher of the two rates.

    Parameters
    ----------
    input_params : CO2CorrosionInput
        Corrosion input parameters.

    Returns
    -------
    CO2CorrosionResult
        Predicted corrosion rate and model details.
    """
    T = input_params.temperature_c
    pCO2 = input_params.co2_partial_pressure_bar

    # de Waard-Milliams base equation
    log_vcor = 5.8 - 1710.0 / (T + 273.15) + 0.67 * math.log10(pCO2)
    vcor = 10.0**log_vcor

    # pH correction (higher pH reduces corrosion)
    if input_params.ph > 4.0:
        ph_factor = 10.0 ** (0.32 * (input_params.ph - 4.0))
        vcor = vcor / ph_factor

    # Fugacity coefficient (issue #6051: replaces a 0.9 step at pCO2 > 10 bar)
    fugacity_corr = 1.0
    if input_params.total_pressure_bar is not None:
        fugacity_corr = 10.0 ** (
            input_params.total_pressure_bar * (0.0031 - 1.4 / (T + 273.15))
        )
        vcor = vcor * fugacity_corr**0.67

    return CO2CorrosionResult(
        corrosion_rate_mm_yr=round(max(vcor, 0.0), 4),
        model_used="de_Waard_Milliams_1975",
        temperature_c=T,
        co2_pressure_bar=pCO2,
        fugacity_correction=fugacity_corr,
    )


# NORSOK M-506 Rev. 2 (June 2005), clause 5.2. Coefficients and pH branches
# checked against NeqSim NorsokM506Rev2.java, blob
# 6fb6544a1c22f6aaee252643efb4638d5654653a. Official tables unchecked.
_M506_KT = {
    5.0: 0.42, 15.0: 1.59, 20.0: 4.762, 40.0: 8.927, 60.0: 10.695,
    80.0: 9.949, 90.0: 6.250, 120.0: 7.770, 150.0: 5.203,
}


def _m506_f_ph(t: float, ph: float) -> float:
    """NORSOK M-506 rev. 2 Table 2: pH function at tabulated temperature ``t``."""
    if t in (5.0, 15.0, 20.0, 40.0):
        if ph < 4.6:
            return 2.0676 - 0.2309 * ph
        a, b = {5.0: (4.342, 1.051), 15.0: (4.986, 1.191)}.get(t, (5.1885, 1.2353))
        return a - b * ph + 0.0708 * ph**2
    if t == 60.0:
        if ph < 4.6:
            return 1.836 - 0.1818 * ph
        return 15.444 - 6.1291 * ph + 0.8204 * ph**2 - 0.0371 * ph**3
    if t == 80.0:
        return 2.6727 - 0.3636 * ph if ph < 4.6 else 331.68 * math.exp(-1.2618 * ph)
    if t == 90.0:
        if ph < 4.57:
            return 3.1355 - 0.4673 * ph
        if ph < 5.62:
            return 21254.0 * math.exp(-2.1811 * ph)
        return 0.4014 - 0.0538 * ph
    if t == 120.0:
        if ph < 4.3:
            return 1.5375 - 0.125 * ph
        if ph < 5.0:
            return 5.9757 - 1.157 * ph
        return 0.546125 - 0.071225 * ph
    # 150 degC
    if ph < 3.8:
        return 1.0
    if ph < 5.0:
        return 17.634 - 7.0945 * ph + 0.715 * ph**2
    return 0.037


def _m506_rate_at(t: float, f_co2: float, ph: float, shear_pa: float) -> float:
    """Corrosion rate at a tabulated temperature: M-506 Eqs. (1) to (3)."""
    kt = _M506_KT[t]
    if t == 5.0:  # Eq. (3): no shear term
        return kt * f_co2**0.36 * _m506_f_ph(t, ph)
    n = 0.36 if t == 15.0 else 0.62  # Eq. (2) at 15 degC, Eq. (1) otherwise
    shear = (shear_pa / 19.0) ** (0.146 + 0.0324 * math.log10(f_co2))
    return kt * f_co2**n * shear * _m506_f_ph(t, ph)


def norsok_m506_co2(
    temperature_c: float,
    *,
    co2_fugacity_bar: float,
    ph: float = 4.5,
    wall_shear_stress_Pa: float = 10.0,
) -> CO2CorrosionResult:
    """Predict CO2 corrosion rate with the NORSOK M-506 rev. 2 (2005) model.

    CR_t = K_t f_CO2^n (S/19)^(0.146 + 0.0324 log f_CO2) f(pH)_t, with
    n = 0.62 from 20 to 150 degC (Eq. 1), n = 0.36 at 15 degC (Eq. 2) and
    no shear term at 5 degC (Eq. 3). K_t is Table 1 and f(pH)_t Table 2.
    Between tabulated temperatures the rate is interpolated linearly
    between the rates at the temperatures above and below (clause 5.2).

    Supply CO2 fugacity by keyword. For partial pressure p in bar and
    fugacity coefficient phi, pass co2_fugacity_bar=phi * p (Eq. 4).
    The caller supplies both pH and wall shear stress.

    The independent comparator is NeqSim NorsokM506Rev2.java (#5789).
    Agreement with the official Rev. 2 tables is not established, especially
    for high-temperature branches and shared pH endpoints (open-6).
    No later edition was checked.

    At shared pH endpoints this implementation follows NeqSim and uses
    the upper interval. At 20 degC, f_CO2 1 bar, S 19 Pa and pH 4.6 this
    gives 4.7822 mm/y, against 4.7880 mm/y from the lower line.

    Non-real inputs, including booleans and text, raise TypeError.
    Nonfinite and out-of-range values raise ValueError.

    Parameters
    ----------
    temperature_c : float
        Temperature [°C], 5 to 150 (M-506 Table 3 range).
    co2_fugacity_bar : float
        CO2 fugacity [bar], 0.1 to 10, used without further correction.
    ph : float
        Solution pH, 3.5 to 6.5 (M-506 Table 3 range).
    wall_shear_stress_Pa : float
        Wall shear stress [Pa], 1 to 150 (M-506 range).

    Returns
    -------
    CO2CorrosionResult
        Predicted corrosion rate. ``co2_fugacity_bar`` is the fugacity as
        supplied; ``co2_pressure_bar`` and ``fugacity_correction`` are None,
        because the function is not given the partial pressure or the
        fugacity coefficient.
    """
    T = _v.in_range("temperature_c", temperature_c, 5.0, 150.0)
    f_co2 = _v.in_range("co2_fugacity_bar", co2_fugacity_bar, 0.1, 10.0)
    ph = _v.in_range("ph", ph, 3.5, 6.5)
    wall_shear_stress_Pa = _v.in_range(
        "wall_shear_stress_Pa", wall_shear_stress_Pa, 1.0, 150.0
    )

    temps = sorted(_M506_KT)
    if T in _M506_KT:
        vcor = _m506_rate_at(T, f_co2, ph, wall_shear_stress_Pa)
    else:
        t_hi = next(t for t in temps if t > T)
        t_lo = temps[temps.index(t_hi) - 1]
        cr_lo = _m506_rate_at(t_lo, f_co2, ph, wall_shear_stress_Pa)
        cr_hi = _m506_rate_at(t_hi, f_co2, ph, wall_shear_stress_Pa)
        vcor = cr_lo + (cr_hi - cr_lo) * (T - t_lo) / (t_hi - t_lo)

    return CO2CorrosionResult(
        corrosion_rate_mm_yr=round(max(vcor, 0.0), 4),
        model_used="NORSOK_M506_rev2",
        temperature_c=T,
        co2_pressure_bar=None,
        co2_fugacity_bar=f_co2,
        fugacity_correction=None,
    )


class GalvanicCorrosionInput(BaseModel):
    """Input for the mixed-potential (Evans diagram) galvanic model.

    All polarisation parameters are explicit inputs; there is no default
    table (issue #2247: no open-literature source was found that gives a
    complete, citable parameter set per material pair). Potentials must be
    on one reference scale (any, e.g. V vs Ag/AgCl/seawater). Current
    densities are in A/m² and Tafel slopes in V/decade.
    """

    anode_corrosion_potential_V: float = Field(
        ..., description="Free corrosion potential of the anode metal E_corr,a [V]"
    )
    anode_corrosion_current_density_A_m2: float = Field(
        ...,
        gt=0,
        description="Anodic Tafel intercept at E_corr,a, i_corr,a [A/m²]",
    )
    anode_tafel_slope_V: float = Field(
        ..., gt=0, description="Anodic Tafel slope beta_a [V/decade]"
    )
    cathode_corrosion_potential_V: float = Field(
        ..., description="Free corrosion potential of the cathode metal E_corr,c [V]"
    )
    cathode_corrosion_current_density_A_m2: float = Field(
        ...,
        gt=0,
        description="Cathodic (O2 reduction) Tafel intercept at E_corr,c, i_corr,c [A/m²]",
    )
    cathode_tafel_slope_V: float = Field(
        ..., gt=0, description="Cathodic Tafel slope beta_c [V/decade] (magnitude)"
    )
    cathode_limiting_current_density_A_m2: float = Field(
        ...,
        gt=0,
        description=(
            "Oxygen-diffusion limiting current density on the cathode i_L [A/m²] "
            "(see oxygen_limiting_current_density); math.inf = activation control only"
        ),
    )
    anode_area_m2: float = Field(..., gt=0, description="Anode wetted area A_a [m²]")
    cathode_area_m2: float = Field(..., gt=0, description="Cathode wetted area A_c [m²]")
    solution_resistance_ohm: float = Field(
        default=0.0,
        ge=0,
        description="Electrolyte (couple) resistance between anode and cathode R_s [ohm]",
    )
    anode_material: Optional[str] = Field(
        default=None,
        description=(
            "Key of CORROSION_RATE_FACTOR for the Faraday conversion (unknown keys "
            "raise); alternatively give molar mass, valence and density"
        ),
    )
    anode_molar_mass_g_mol: Optional[float] = Field(default=None, gt=0)
    anode_valence: Optional[int] = Field(default=None, gt=0)
    anode_density_kg_m3: Optional[float] = Field(default=None, gt=0)

    @model_validator(mode="after")
    def _check(self) -> "GalvanicCorrosionInput":
        if self.cathode_corrosion_potential_V <= self.anode_corrosion_potential_V:
            raise ValueError(
                "cathode_corrosion_potential_V must be more positive (noble) than "
                "anode_corrosion_potential_V; swap the metals"
            )
        if self.anode_material is not None:
            if self.anode_material not in CORROSION_RATE_FACTOR:
                raise ValueError(
                    f"unknown anode_material {self.anode_material!r}; expected one of "
                    f"{sorted(CORROSION_RATE_FACTOR)} or explicit molar mass, "
                    "valence and density"
                )
        elif (
            self.anode_molar_mass_g_mol is None
            or self.anode_valence is None
            or self.anode_density_kg_m3 is None
        ):
            raise ValueError(
                "give anode_material or all of anode_molar_mass_g_mol, "
                "anode_valence and anode_density_kg_m3"
            )
        return self

    def rate_factor(self) -> float:
        """Faraday penetration factor [mm/yr per mA/m²] for the anode metal."""
        if self.anode_material is not None:
            return CORROSION_RATE_FACTOR[self.anode_material]
        if (
            self.anode_molar_mass_g_mol is None
            or self.anode_valence is None
            or self.anode_density_kg_m3 is None
        ):  # pragma: no cover - guarded by the validator
            raise ValueError("anode Faraday data missing")
        return faraday_rate_factor(
            self.anode_molar_mass_g_mol, self.anode_valence, self.anode_density_kg_m3
        )


#: Assumptions of :func:`galvanic_corrosion` that are NOT from the cited
#: source (owner decision 2026-09-27: keep, but flag them).
GALVANIC_MODEL_ASSUMPTIONS: tuple[str, ...] = (
    "MODELLING ASSUMPTION, not from the cited source (CNWRA 97-010): "
    "reverse-reaction ('-1') terms. The anode's own cathodic reaction is held "
    "potential-independent at i_corr,a, so I/A_a = i_corr,a*(10**((E-E_corr,a)/beta_a) - 1); "
    "the cathode's own anodic (passive) current is held at i_O2(E_corr,c), so "
    "I/A_c = i_O2(E) - i_O2(E_corr,c). This keeps the couple potential between "
    "the two free potentials.",
    "Anode dissolution follows a single Tafel line (no passivation or "
    "concentration effects on the anode).",
)


class GalvanicCorrosionResult(BaseModel):
    """Result of the mixed-potential galvanic model."""

    couple_potential_V: float = Field(
        ...,
        description=(
            "Potential of the anode surface in the couple [V]; equals the cathode "
            "potential when solution_resistance_ohm = 0"
        ),
    )
    anode_potential_V: float = Field(..., description="Polarised anode potential [V]")
    cathode_potential_V: float = Field(..., description="Polarised cathode potential [V]")
    galvanic_current_A: float = Field(..., description="Net galvanic current I_g [A]")
    galvanic_current_density_A_m2: float = Field(
        ..., description="Net galvanic current density on the anode I_g/A_a [A/m²]"
    )
    anodic_current_density_A_m2: float = Field(
        ...,
        description=(
            "Total anodic dissolution current density on the anode "
            "i_corr,a + I_g/A_a [A/m²]"
        ),
    )
    cathodic_current_density_A_m2: float = Field(
        ..., description="Net cathodic current density on the cathode I_g/A_c [A/m²]"
    )
    diffusion_fraction: float = Field(
        ...,
        description="O2-reduction current / i_L on the cathode (1 = fully diffusion limited)",
    )
    corrosion_rate_mm_yr: float = Field(
        ...,
        description="Anode penetration rate from the total anodic current density [mm/yr]",
    )
    galvanic_corrosion_rate_mm_yr: float = Field(
        ..., description="Part of the rate caused by the coupling, from I_g/A_a [mm/yr]"
    )
    area_ratio: float = Field(..., description="Cathode-to-anode area ratio A_c/A_a")
    converged: bool = Field(..., description="Bracketed root finder converged")
    residual_V: float = Field(..., description="Potential-balance residual at the root [V]")
    model_assumptions: list[str] = Field(
        default_factory=lambda: list(GALVANIC_MODEL_ASSUMPTIONS),
        description="Modelling assumptions not taken from the cited source",
    )


def oxygen_limiting_current_density(
    diffusion_coefficient_m2_s: float,
    bulk_concentration_mol_m3: float,
    diffusion_layer_thickness_m: float,
    electrons: int = 4,
) -> float:
    """Oxygen-diffusion limiting current density i_L = n F D C_bulk / delta [A/m²].

    The limiting term of Dunn & Cragnolino (1997), CNWRA 97-010 eq. 2-26
    (n = 4 electrons per O2). All inputs are required physical data; this
    module carries no default dissolved-oxygen or diffusion-layer value.
    """
    _v.positive("electrons", electrons)
    for name, v in (
        ("diffusion_coefficient_m2_s", diffusion_coefficient_m2_s),
        ("bulk_concentration_mol_m3", bulk_concentration_mol_m3),
        ("diffusion_layer_thickness_m", diffusion_layer_thickness_m),
    ):
        if not v > 0:
            raise ValueError(f"{name} must be positive")
    return (
        electrons
        * FARADAY_C_PER_MOL
        * diffusion_coefficient_m2_s
        * bulk_concentration_mol_m3
        / diffusion_layer_thickness_m
    )


def _o2_reduction_density(p: GalvanicCorrosionInput, potential_V: float) -> float:
    """O2 reduction on the cathode: Tafel with diffusion limit (eq. 2-26).

    ``i_act = i_corr,c * 10**(-(E - E_corr,c)/beta_c)``;
    ``i_O2 = i_act / (1 + i_act/i_L)``, i.e. ``1/i_O2 = 1/i_act + 1/i_L``.
    """
    i_act: float = p.cathode_corrosion_current_density_A_m2 * math.pow(
        10.0, -(potential_V - p.cathode_corrosion_potential_V) / p.cathode_tafel_slope_V
    )
    i_lim = p.cathode_limiting_current_density_A_m2
    return i_act if math.isinf(i_lim) else i_act / (1.0 + i_act / i_lim)


def _anode_potential(p: GalvanicCorrosionInput, current_A: float) -> float:
    """E_a(I): invert ``I/A_a = i_corr,a * (10**((E-E_corr,a)/beta_a) - 1)``."""
    return p.anode_corrosion_potential_V + p.anode_tafel_slope_V * math.log10(
        1.0 + current_A / (p.anode_area_m2 * p.anode_corrosion_current_density_A_m2)
    )


def _cathode_potential(p: GalvanicCorrosionInput, current_A: float) -> float:
    """E_c(I): invert ``I/A_c = i_O2(E) - i_O2(E_corr,c)`` (net cathodic current)."""
    i_lim = p.cathode_limiting_current_density_A_m2
    i_o2 = current_A / p.cathode_area_m2 + _o2_reduction_density(
        p, p.cathode_corrosion_potential_V
    )
    if math.isinf(i_lim):
        i_act = i_o2
    else:
        if i_o2 >= i_lim:
            return -math.inf
        i_act = i_o2 * i_lim / (i_lim - i_o2)
    return p.cathode_corrosion_potential_V - p.cathode_tafel_slope_V * math.log10(
        i_act / p.cathode_corrosion_current_density_A_m2
    )


_LN10 = math.log(10.0)



def galvanic_corrosion(
    input_params: GalvanicCorrosionInput,
    *,
    experimental: bool = False,
) -> GalvanicCorrosionResult:
    """Galvanic coupling by mixed-potential theory (Evans diagram).

    Kinetics (Dunn & Cragnolino 1997, CNWRA 97-010, eqs. 2-2, 2-3, 2-26 and
    Fig. 2-4; Wagner-Traud mixed-potential hypothesis), decadic Tafel form:

    * anode, net anodic current density (self-corrosion cathodic reaction
      taken as potential-independent, i.e. oxygen-diffusion controlled, at
      ``i_corr,a`` -- see the modelling assumption below):
      ``I/A_a = i_corr,a * (10**((E_a - E_corr,a)/beta_a) - 1)``
    * cathode, O2 reduction with diffusion limit, net of the cathode's own
      (potential-independent, passive) anodic current that balances it at
      ``E_corr,c``:
      ``i_O2(E) = i_act/(1 + i_act/i_L)``,
      ``i_act = i_corr,c * 10**(-(E - E_corr,c)/beta_c)``,
      ``I/A_c = i_O2(E_c) - i_O2(E_corr,c)``
    * ohmic drop: ``E_c(I) - E_a(I) - I*R_s = 0``

    The balance falls strictly from ``E_corr,c - E_corr,a > 0`` at I = 0 to
    -inf (the cathode diffusion plateau, or I -> inf without a limit), so
    the root is unique and lies with ``E_corr,a < E_a <= E_c < E_corr,c``.
    It is bracketed in ln(I) and solved with Brent's method.

    Corrosion rate = total anodic density ``i_corr,a + I/A_a`` [mA/m²] x
    :func:`faraday_rate_factor`; the galvanic part alone is reported too.

    Modelling assumption (not from the cited source)
    ------------------------------------------------
    The reverse-reaction ("-1") terms above are this module's assumption:
    CNWRA 97-010 gives the Tafel and diffusion-limit expressions, not this
    closure. The anode's cathodic partial reaction is fixed at
    ``i_corr,a`` and the cathode's passive anodic current at
    ``i_O2(E_corr,c)``, both independent of potential. The result lists it
    in ``model_assumptions`` (:data:`GALVANIC_MODEL_ASSUMPTIONS`).

    Experimental
    ------------
    Provisional literature model (issue #2247). BS PD 6484 is not on
    file, so the model stays behind ``experimental=True``; calling without
    it raises
    :class:`~digitalmodel.cathodic_protection._experimental.ExperimentalModelError`.

    Raises
    ------
    ExperimentalModelError
        If ``experimental`` is false.
    """
    require_experimental(
        experimental,
        model="corrosion_rate.galvanic_corrosion",
        reason=(
            "mixed-potential model built from open literature (CNWRA 97-010); "
            "method and parameters not yet checked against a standard"
        ),
        standard="BS PD 6484",
    )
    p = input_params

    def balance(ln_current: float) -> float:
        current = math.exp(ln_current)
        return (
            _cathode_potential(p, current)
            - _anode_potential(p, current)
            - current * p.solution_resistance_ohm
        )

    # Lower bracket: a current far below both Tafel-intercept currents.
    lo = math.log(
        min(
            p.anode_corrosion_current_density_A_m2 * p.anode_area_m2,
            p.cathode_corrosion_current_density_A_m2 * p.cathode_area_m2,
        )
    ) - 12.0 * _LN10
    while balance(lo) <= 0.0:  # pragma: no cover - balance(0+) = E_c0 - E_a0 > 0
        lo -= _LN10

    # Upper bracket: grow (no limit) or approach the diffusion plateau.
    if math.isinf(p.cathode_limiting_current_density_A_m2):
        i_cap = math.inf
    else:
        i_cap = p.cathode_area_m2 * (
            p.cathode_limiting_current_density_A_m2
            - _o2_reduction_density(p, p.cathode_corrosion_potential_V)
        )
    hi: Optional[float] = None
    if math.isinf(i_cap):
        candidate = lo
        for _ in range(400):
            candidate += _LN10
            if balance(candidate) < 0.0:
                hi = candidate
                break
    else:
        for k in range(1, 16):
            candidate = math.log(i_cap * (1.0 - 10.0 ** (-k)))
            if candidate > lo and balance(candidate) < 0.0:
                hi = candidate
                break

    if hi is not None:
        ln_root, info = brentq(
            balance, lo, hi, xtol=1e-13, rtol=1e-13, maxiter=200, full_output=True
        )
        converged = bool(info.converged)
        current = math.exp(ln_root)
    else:
        # Balance still positive within 1e-15 of the plateau: diffusion limited.
        converged = False
        current = i_cap * (1.0 - 1e-15)

    e_a = _anode_potential(p, current)
    e_c = _cathode_potential(p, current)
    residual = e_c - e_a - current * p.solution_resistance_ohm
    i_galv = current / p.anode_area_m2
    i_anodic = p.anode_corrosion_current_density_A_m2 + i_galv
    diffusion_fraction = (
        0.0
        if math.isinf(p.cathode_limiting_current_density_A_m2)
        else _o2_reduction_density(p, e_c) / p.cathode_limiting_current_density_A_m2
    )
    factor = p.rate_factor()

    return GalvanicCorrosionResult(
        couple_potential_V=e_a,
        anode_potential_V=e_a,
        cathode_potential_V=e_c,
        galvanic_current_A=current,
        galvanic_current_density_A_m2=i_galv,
        anodic_current_density_A_m2=i_anodic,
        cathodic_current_density_A_m2=current / p.cathode_area_m2,
        diffusion_fraction=diffusion_fraction,
        corrosion_rate_mm_yr=i_anodic * 1000.0 * factor,
        galvanic_corrosion_rate_mm_yr=i_galv * 1000.0 * factor,
        area_ratio=p.cathode_area_m2 / p.anode_area_m2,
        converged=converged,
        residual_V=residual,
    )


def pitting_rate_estimate(
    general_corrosion_rate_mm_yr: float,
    pitting_factor: float = 3.0,
    confidence_level: str = "mean",
) -> float:
    """Estimate pitting corrosion rate from general corrosion rate.

    Pitting rate = general_rate * pitting_factor * adjustment, where the
    adjustment depends on confidence_level:
        - "mean": 1
        - "p90": 5/3
        - "maximum": 10/3
    With the default pitting_factor of 3.0 the effective factors are 3.0
    (mean), 5.0 (p90) and 10.0 (maximum); another pitting_factor scales all
    three in proportion.
    No source is cited in this module for these values.

    Parameters
    ----------
    general_corrosion_rate_mm_yr : float
        General (uniform) corrosion rate [mm/year].
    pitting_factor : float
        Mean ratio of pit depth to general corrosion depth; "p90" and
        "maximum" multiply it by 5/3 and 10/3.
    confidence_level : str
        "mean", "p90", or "maximum", ignoring case and surrounding whitespace.

    Returns
    -------
    float
        Estimated pitting rate [mm/year].

    Raises
    ------
    ValueError
        If confidence_level is not a string naming one of the three levels.
    """
    _v.non_negative("general_corrosion_rate_mm_yr", general_corrosion_rate_mm_yr)
    _v.positive("pitting_factor", pitting_factor)
    factor_adjustment = {
        "mean": 1.0,
        "p90": 5.0 / 3.0,
        "maximum": 10.0 / 3.0,
    }

    level = confidence_level.strip().lower() if isinstance(confidence_level, str) else ""
    if level not in factor_adjustment:
        raise ValueError(
            f"confidence_level must be one of {', '.join(factor_adjustment)}, "
            f"got {confidence_level!r}"
        )
    adjustment = factor_adjustment[level]
    return general_corrosion_rate_mm_yr * pitting_factor * adjustment
