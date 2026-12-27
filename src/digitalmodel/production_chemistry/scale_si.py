# ABOUTME: Mineral-scale saturation indices (SI = log10 IAP/Ksp) in the Oddo–Tomson
# ABOUTME: conditional-solubility framework: calcite (CO2-partitioned), sulfates, halite.

"""Produced-water mineral-scale saturation indices (Oddo–Tomson framework).

Basis
-----
Oddo, J.E. and Tomson, M.B., "Why Scale Forms in the Oil Field and Methods
To Predict It", *SPE Production & Facilities* 9(1), 1994 (SPE-21710-PA).
That paper is the practitioner-standard scale-prediction framework:

* every scale family is scored by a saturation index
  ``SI = log10(IAP / Ksp_cond)``, where IAP is the ion-activity (here
  ion-concentration) product and ``Ksp_cond`` is a *conditional* solubility
  product correlated empirically as a polynomial in temperature, pressure,
  and ionic strength (the activity coefficients are absorbed into the
  conditional constant);
* for calcite the carbonate system is handled through CO2 partitioning —
  the in-situ pH is controlled by the CO2 content of the gas phase at the
  local T/P, so the calcite SI is written either in a pH form
  (``SI = log10([Ca][HCO3]) + pH - K(T, P, I)``) or, preferably, in a
  gas-CO2 form that needs no measured pH
  (``SI = log10([Ca][HCO3]^2 / fCO2) + K(T, P, I)``);
* the sulfate scales (gypsum / hemihydrate / anhydrite, barite, celestite)
  and halite use the plain conditional-solubility form
  ``SI = log10([M][X]) + pK_cond(T, P, I)``.

Coefficient honesty statement (IMPORTANT)
-----------------------------------------
The polynomial *form* above is the published Oddo–Tomson framework.  The
numeric coefficient sets shipped in :data:`DEFAULT_COEFFICIENTS` are **not**
transcribed from the 1994 paper — they are configurable defaults constructed
to be physically consistent:

* anchored at 25 degC / 1 atm / zero ionic strength to standard-handbook
  thermodynamic solubility products and carbonate equilibrium constants
  (order: pKsp calcite 8.48, barite 9.98, celestite 6.63, gypsum 4.58,
  anhydrite 4.36; pK1/pK2 carbonic acid 6.35/10.33; CO2 Henry constant
  pKH ~ 1.47 in molal/bar);
* with temperature, pressure, and ionic-strength trends that reproduce the
  well-known qualitative behaviors (calcite SI rises with temperature and
  with pressure drop; barite solubility increases with temperature up to
  ~100 degC, then falls; gypsum→anhydrite stability crossover near ~40 degC;
  salting-in at moderate ionic strength).

Calibrate/override the coefficients (``coefficients=`` argument) against a
trusted dataset before any quantitative use.  Every result carries a
``basis`` string restating this.

Other engineering assumptions (documented, deliberate)
------------------------------------------------------
* Concentrations are entered in mg/L and converted to mol/L; mol/L is used
  interchangeably with molality (dilute-solution assumption — at very high
  TDS this adds error that the conditional constants partially absorb).
  Halite is the exception: it matters only near saturation (~26 wt %),
  where mol/L is 12 % below mol/kg, so its IAP uses molality from the
  solution density (given, or estimated from TDS).
* Brine mixing is ideal-volumetric: species concentrations mix linearly
  with volume fraction; hydrogen-ion concentration (not pH) mixes linearly.
  No precipitation/re-equilibration during mixing is modeled — the sweep
  answers "what is the *tendency* of the freshly mixed water".
* CO2 fugacity is approximated by its partial pressure (fugacity
  coefficient 1.0) — a configurable hook absorbs non-ideality into the
  conditional constant.
* Water of hydration (gypsum) and the water activity are absorbed into the
  conditional constants.

Units: temperature degF, pressure psia, concentrations mg/L, ionic
strength mol/L.
"""

from __future__ import annotations

import math
from dataclasses import dataclass, field, fields, replace
from typing import Iterable, Mapping, Optional, Sequence, Tuple

import pandas as pd

from digitalmodel.common.validate import finite, in_range, positive, real

__all__ = [
    "BrineComposition",
    "CorrelationCoefficients",
    "DEFAULT_COEFFICIENTS",
    "SCALE_FAMILIES",
    "ScaleIndexResult",
    "default_coefficients",
    "ionic_strength",
    "mix_brines",
    "mixing_sweep",
    "saturation_indices",
    "si_profile",
]

# ---------------------------------------------------------------------------
# Ion bookkeeping (derivation-anchored: molecular weights and charges are
# standard-handbook values; ionic strength is the textbook definition).
# ---------------------------------------------------------------------------

#: (molecular weight g/mol, ionic charge) per BrineComposition field.
ION_PROPERTIES: Mapping[str, Tuple[float, int]] = {
    "na": (22.990, +1),
    "k": (39.098, +1),
    "mg": (24.305, +2),
    "ca": (40.078, +2),
    "sr": (87.620, +2),
    "ba": (137.327, +2),
    "fe": (55.845, +2),
    "cl": (35.453, -1),
    "so4": (96.060, -2),
    "hco3": (61.016, -1),
}

SCALE_FAMILIES: Tuple[str, ...] = (
    "calcite",
    "gypsum",
    "hemihydrate",
    "anhydrite",
    "barite",
    "celestite",
    "halite",
)


def _exact_bounds(
    name: str, value: object, low: int, high: Optional[int] = None
) -> float:
    """Refuse a non-finite ``value`` or one outside ``[low, high]``.

    Check the original value before returning a float for arithmetic.
    ``Fraction(2**54 + 1, 2**54)`` rounds to 1.0 and a tiny
    negative Fraction or Decimal rounds to -0.0, so both passed the float
    check while the out-of-range value was kept.  The bounds are therefore
    compared on the original scalar (exact for int, Fraction, Decimal and
    NumPy scalars, including long double), after the finiteness check.
    The bounds are ints so that a Decimal compare never signals
    ``decimal.FloatOperation`` when a caller traps it.
    """
    number = finite(name, value)
    if value < low or (high is not None and value > high):
        span = f"in [{low}, {high}]" if high is not None else f">= {low}"
        raise ValueError(f"{name} must be {span}, got {value!r}")
    return number


@dataclass
class BrineComposition:
    """Produced-water ion composition (all concentrations in mg/L).

    ``hco3`` is the bicarbonate alkalinity expressed as mg/L HCO3-.
    ``ph`` is the measured pH (optional); ``co2_mole_fraction_gas`` is the
    CO2 mole fraction in the associated gas (optional).  When the CO2
    fraction is given the calcite SI uses the Oddo–Tomson gas-CO2 route
    (in-situ pH recomputed at each T/P); otherwise the measured-pH route.
    """

    na: float = 0.0
    k: float = 0.0
    mg: float = 0.0
    ca: float = 0.0
    sr: float = 0.0
    ba: float = 0.0
    fe: float = 0.0
    cl: float = 0.0
    so4: float = 0.0
    hco3: float = 0.0
    tds: Optional[float] = None
    ph: Optional[float] = None
    co2_mole_fraction_gas: Optional[float] = None
    density_g_ml: Optional[float] = None

    def __post_init__(self) -> None:
        # NaN is refused, not passed through: a NaN SI means "family not
        # applicable" downstream, so a NaN input would read as no scaling.
        for name in ION_PROPERTIES:
            value = _exact_bounds(f"{name} concentration (mg/L)", getattr(self, name), 0)
            setattr(self, name, value)
        if self.tds is not None:
            self.tds = _exact_bounds("tds (mg/L)", self.tds, 0)
            if self.tds == 0 and any(getattr(self, name) for name in ION_PROPERTIES):
                raise ValueError("tds cannot be zero with dissolved ions")
        if self.ph is not None:
            self.ph = finite("ph", self.ph)
        if self.co2_mole_fraction_gas is not None:
            self.co2_mole_fraction_gas = _exact_bounds(
                "co2_mole_fraction_gas", self.co2_mole_fraction_gas, 0, 1
            )
        # Density: None or NaN means "estimate from TDS".  A given value must
        # be a finite real (bool, inf, text, complex, timedelta refused) and
        # leave a water mass in (0, 1.05] kg/L: a litre of solution cannot
        # hold more water than about 1.0 kg, so 1198.4 (kg/m3 typed as g/mL)
        # is refused instead of scoring a saturated brine as far from scale.
        if self.density_g_ml is not None:
            density = real("density_g_ml", self.density_g_ml)
            if not math.isnan(density):
                finite("density_g_ml", density)
                in_range(
                    "density_g_ml water mass (kg/L)",
                    density - float(self.tds_mg_l) / 1.0e6,
                    0, _MAX_WATER_KG_PER_L, low_inclusive=False,
                )

    @property
    def solution_density_g_ml(self) -> float:
        """Solution density: the given value, else estimated from TDS.

        The estimate solves the McCain brine-density correlation at standard
        conditions, as published by Tomaszewska and Pajak (2012), eq. 3,
        citing McCain (1991):
        ``rho [lb/ft3] = 62.368 + 0.438603 S + 1.60074e-3 S^2``
        (S = wt % solids), together with ``S = TDS / (10 * rho)`` for TDS in
        g/L, i.e. ``S = TDS / (10000 * rho)`` for TDS in mg/L and rho in
        g/mL.  Each iterate is converted from lb/ft3 to g/mL with
        0.45359237 / 0.3048**3 / 1000 (NIST SP 811, B.8; 1 lb/ft3 =
        16.01846 kg/m3), so pure water reads 0.99903952 g/mL.  NaN counts as
        not given.  Raises ValueError if the iteration does not converge.
        """
        if _given(self.density_g_ml):
            return float(self.density_g_ml)
        tds = float(self.tds_mg_l)
        rho = 1.0
        for _ in range(_DENSITY_MAX_ITER):
            s_wt = tds / (1.0e4 * rho)
            new = (
                62.368 + 0.438603 * s_wt + 1.60074e-3 * s_wt**2
            ) * _LB_FT3_TO_G_ML
            if not math.isfinite(new) or new <= 0.0:
                break
            if abs(new - rho) < 1e-12:
                return new
            rho = new
        raise ValueError(
            f"brine density estimate did not converge for TDS {tds:g} mg/L; "
            "give density_g_ml"
        )

    def water_kg_per_l(self) -> float:
        """Mass of water per litre of solution: density minus TDS (kg/L).

        Raises ValueError if the result is not finite and positive.
        """
        water = self.solution_density_g_ml - self.tds_mg_l / 1.0e6
        if not (math.isfinite(water) and water > 0.0):
            raise ValueError(
                f"water mass {water:g} kg/L is not positive; density "
                "estimate is nonphysical for this TDS"
            )
        return water

    def molality(self, ion: str) -> float:
        """Concentration of ``ion`` in mol/kg water (from mg/L and density)."""
        return self.molarity(ion) / self.water_kg_per_l()

    def molarity(self, ion: str) -> float:
        """Concentration of ``ion`` in mol/L (from mg/L)."""
        mw, _z = ION_PROPERTIES[ion]
        return getattr(self, ion) / mw / 1000.0

    @property
    def tds_mg_l(self) -> float:
        """TDS in mg/L — the given value, else the sum of listed ions."""
        if self.tds is not None:
            return self.tds
        return sum(getattr(self, name) for name in ION_PROPERTIES)

    def ionic_strength(self) -> float:
        """Ionic strength I = 1/2 * sum(c_i * z_i^2) in mol/L."""
        return 0.5 * sum(
            self.molarity(name) * z * z for name, (_mw, z) in ION_PROPERTIES.items()
        )


_LB_FT3_TO_G_ML = 0.45359237 / 0.3048**3 / 1000.0
_DENSITY_MAX_ITER = 200
#: Upper bound on water mass per litre of solution (kg/L); pure water is
#: at most 0.99997 kg/L (4 degC), so 1.05 only catches unit mistakes.
_MAX_WATER_KG_PER_L = 1.05


def _given(x: Optional[float]) -> bool:
    return x is not None and not math.isnan(x)


def ionic_strength(brine: BrineComposition) -> float:
    """Module-level convenience for :meth:`BrineComposition.ionic_strength`."""
    return brine.ionic_strength()


# ---------------------------------------------------------------------------
# Conditional-constant correlation (the Oddo–Tomson polynomial form).
# ---------------------------------------------------------------------------


@dataclass(frozen=True)
class CorrelationCoefficients:
    """One conditional-constant polynomial in the Oddo–Tomson form.

    ``value(T, P, I) = a0 + a_t*T + a_t2*T^2 + a_t3*T^3 + a_p*P
                       + a_sqrt_i*sqrt(I) + a_i*I``

    with T in degF, P in psia, I in mol/L.  Depending on the family the
    value is used as a conditional pKsp (sulfates, halite) or as the
    lumped carbonate-system constant (calcite pH / gas-CO2 routes).
    """

    a0: float = 0.0
    a_t: float = 0.0
    a_t2: float = 0.0
    a_t3: float = 0.0
    a_p: float = 0.0
    a_sqrt_i: float = 0.0
    a_i: float = 0.0

    def __post_init__(self) -> None:
        for coefficient in fields(self):
            name = coefficient.name
            object.__setattr__(self, name, finite(name, getattr(self, name)))

    def value(self, t_f: float, p_psia: float, i_molar: float) -> float:
        if i_molar < 0:
            raise ValueError("ionic strength must be >= 0")
        # Python floats: NumPy integer inputs would wrap around in t_f**3.
        t_f = float(t_f)
        return (
            self.a0
            + self.a_t * t_f
            + self.a_t2 * t_f**2
            + self.a_t3 * t_f**3
            + self.a_p * p_psia
            + self.a_sqrt_i * math.sqrt(i_molar)
            + self.a_i * i_molar
        )


#: Configurable default coefficient sets — see the module docstring
#: "Coefficient honesty statement".  These are physically-consistent
#: defaults in the published Oddo–Tomson functional form, anchored to
#: standard 25 degC thermodynamic constants; they are NOT the coefficient
#: values printed in the 1994 paper.  Override via ``coefficients=``.
DEFAULT_COEFFICIENTS: Mapping[str, CorrelationCoefficients] = {
    # Carbonate constants (issue #6047).  T terms are a cubic least-squares
    # fit (I = 0, 14.7 psia, 1 degC grid, 77-302 degF) to the mean of the
    # analytical log K expressions in the USGS PHREEQC databases wateq4f.dat,
    # phreeqc.dat and llnl.dat (usgs-coupled/phreeqc3 commit c58ac3f, 21 Dec
    # 2026), all without a pressure correction.  PHREEQC's gas standard
    # state is 1 atm, so the gas constants add log10(101325 / 6894.757)
    # = 1.167198 to move fCO2 to psia.  Max residual 0.0025 log units; the
    # tests recompute the targets from the transcribed expressions.
    #
    # SI = log10(mCa * mHCO3) + pH - K(T,P,I); K = log K(CaCO3 + H+ =
    # Ca+2 + HCO3-) = log Ksp,calcite + pK2.  Database mean
    # K = 1.852 / 1.349 / 0.815 / 0.138 at 25 / 60 / 100 / 150 degC.
    "calcite_ph": CorrelationCoefficients(
        a0=2.548, a_t=-9.93e-3, a_t2=1.256e-5, a_t3=-2.03e-8, a_p=3.5e-5,
        a_sqrt_i=2.55, a_i=-1.0,
    ),
    # SI = log10(mCa * mHCO3^2 / fCO2[psia]) + K(T,P,I);
    # K = pKH + pK1 + pKsp,calcite - pK2 + 1.167198 (atm -> psia).
    # Database mean K = 7.138 / 7.888 / 8.738 / 9.842 at 25 / 60 / 100 /
    # 150 degC.
    "calcite_co2": CorrelationCoefficients(
        a0=6.188, a_t=1.28e-2, a_t2=-6.698e-6, a_t3=1.455e-8, a_p=-3.5e-5,
        a_sqrt_i=-3.05, a_i=1.2,
    ),
    # In-situ pH estimate from the gas CO2 fraction:
    # pH = log10(mHCO3 / fCO2[psia]) + K(T,I); K = pKH + pK1 + 1.167198.
    # Database mean K = 8.990 / 9.237 / 9.553 / 9.980 at 25 / 60 / 100 /
    # 150 degC.  The coefficients are the sums of the calcite_ph and
    # calcite_co2 ones, so K_ph_from_co2 = K_calcite_ph + K_calcite_co2 at
    # every ionic strength (substituting this pH into the measured-pH route gives the
    # gas-CO2 route); the a_p terms of those two cancel.
    "ph_from_co2": CorrelationCoefficients(
        a0=8.736, a_t=2.87e-3, a_t2=5.862e-6, a_t3=-5.75e-9, a_sqrt_i=-0.50,
        a_i=0.20,
    ),
    # Sulfates & halite: SI = log10(m_cation * m_anion) + pKsp_cond(T,P,I).
    # Gypsum CaSO4.2H2O — pKsp(77F) ~ 4.58, solubility max near ~104F.
    "gypsum": CorrelationCoefficients(
        a0=4.701, a_t=-2.5e-3, a_t2=1.2e-5, a_p=-4.0e-5, a_sqrt_i=-4.0, a_i=1.7
    ),
    # Hemihydrate CaSO4.0.5H2O — metastable/more soluble than gypsum at low
    # T, strongly retrograde; crosses gypsum near ~180F.
    "hemihydrate": CorrelationCoefficients(
        a0=2.783, a_t=1.1e-2, a_p=-4.0e-5, a_sqrt_i=-4.0, a_i=1.7
    ),
    # Anhydrite CaSO4 — pKsp(77F) ~ 4.36, retrograde; gypsum/anhydrite
    # stability crossover near ~104F (~40 degC).
    "anhydrite": CorrelationCoefficients(
        a0=3.744, a_t=8.0e-3, a_p=-4.0e-5, a_sqrt_i=-4.0, a_i=1.7
    ),
    # Barite BaSO4 — solubility maximum (pKsp minimum) near 210F / 100C,
    # increases with P.  T terms least-squares fitted (I = 0, 14.7 psia) to
    # the mean of the USGS PHREEQC databases (wateq4f, phreeqc, llnl):
    # pKsp = 9.956 / 9.617 / 9.523 / 9.731 at 25 / 60 / 100 / 150 degC;
    # residuals < 0.02 (issue #6046).  Fitted range 77-302 degF.
    "barite": CorrelationCoefficients(
        a0=10.618, a_t=-1.0597e-2, a_t2=2.541e-5, a_p=-5.0e-5, a_sqrt_i=-4.0,
        a_i=1.7,
    ),
    # Celestite SrSO4 — pKsp(77F) ~ 6.63, mildly retrograde above ambient.
    "celestite": CorrelationCoefficients(
        a0=6.399, a_t=3.0e-3, a_p=-4.0e-5, a_sqrt_i=-4.0, a_i=1.7
    ),
    # Halite NaCl — molal constant (IAP in mol/kg water) anchored so a
    # saturated NaCl brine (6.153 mol/kg Na and Cl at 77F) sits at SI ~ 0; solubility nearly flat,
    # slightly increasing with T.  (Framework form; halite is scored on the
    # same conditional-solubility basis, not from an Oddo–Tomson table.)
    "halite": CorrelationCoefficients(a0=-1.561, a_t=-2.0e-4),
}


def default_coefficients() -> dict[str, CorrelationCoefficients]:
    """A mutable copy of :data:`DEFAULT_COEFFICIENTS` for user calibration."""
    return dict(DEFAULT_COEFFICIENTS)


# ---------------------------------------------------------------------------
# Saturation indices
# ---------------------------------------------------------------------------

_BASIS_PREFIX = (
    "Oddo-Tomson conditional-solubility SI framework (SPE Prod & Facilities "
    "9(1), 1994)"
)
_BASIS_HONESTY = (
    "coefficients are configurable physically-consistent defaults anchored "
    "to standard 25 degC constants, NOT verified paper values — calibrate "
    "before quantitative use"
)


@dataclass(frozen=True)
class ScaleIndexResult:
    """Saturation index for one scale family at one (T, P) state."""

    family: str
    si: float
    log10_iap: float
    pk_cond: float
    basis: str
    details: Mapping[str, float] = field(default_factory=dict)


def _log10_or_nan(x: float) -> float:
    return math.log10(x) if x > 0.0 else float("nan")


def _sulfate_type_result(
    family: str,
    cation: str,
    brine: BrineComposition,
    t_f: float,
    p_psia: float,
    i_molar: float,
    coeff: CorrelationCoefficients,
    anion: str = "so4",
    label: str = "sulfate",
    molal: bool = False,
) -> ScaleIndexResult:
    conc = brine.molality if molal else brine.molarity
    m_cat = conc(cation)
    m_an = conc(anion)
    log_iap = _log10_or_nan(m_cat * m_an)
    pk = coeff.value(t_f, p_psia, i_molar)
    si = log_iap + pk
    details = {"ionic_strength_mol_l": i_molar}
    if molal:
        details["water_kg_per_l"] = brine.water_kg_per_l()
    basis = (
        f"{_BASIS_PREFIX}: {label} conditional-solubility form "
        f"SI = log10([{cation.upper()}][{anion.upper()}]) + pKsp_cond(T,P,I); "
        f"{_BASIS_HONESTY}"
    )
    return ScaleIndexResult(
        family=family,
        si=si,
        log10_iap=log_iap,
        pk_cond=pk,
        basis=basis,
        details=details,
    )


def _calcite_result(
    brine: BrineComposition,
    t_f: float,
    p_psia: float,
    i_molar: float,
    coefficients: Mapping[str, CorrelationCoefficients],
) -> ScaleIndexResult:
    m_ca = brine.molarity("ca")
    m_hco3 = brine.molarity("hco3")
    details: dict[str, float] = {"ionic_strength_mol_l": i_molar}

    if brine.co2_mole_fraction_gas is not None and brine.co2_mole_fraction_gas > 0:
        # Gas-CO2 route (preferred: in-situ pH follows CO2 partitioning at
        # the local T/P instead of trusting a surface-measured pH).
        f_co2 = brine.co2_mole_fraction_gas * p_psia  # fugacity coeff = 1.0
        coeff = coefficients["calcite_co2"]
        log_iap = _log10_or_nan(m_ca * m_hco3**2 / f_co2)
        k = coeff.value(t_f, p_psia, i_molar)
        si = log_iap + k
        ph_est = _log10_or_nan(m_hco3 / f_co2) + coefficients["ph_from_co2"].value(
            t_f, p_psia, i_molar
        )
        details["f_co2_psia"] = f_co2
        details["estimated_ph"] = ph_est
        basis = (
            f"{_BASIS_PREFIX}: calcite gas-CO2 route "
            "SI = log10([Ca][HCO3]^2 / fCO2) + K(T,P,I) with in-situ pH from "
            f"CO2 partitioning (fugacity coeff = 1.0); {_BASIS_HONESTY}"
        )
        return ScaleIndexResult("calcite", si, log_iap, k, basis, details)

    if brine.ph is not None:
        coeff = coefficients["calcite_ph"]
        log_iap = _log10_or_nan(m_ca * m_hco3)
        k = coeff.value(t_f, p_psia, i_molar)
        si = log_iap + brine.ph - k
        basis = (
            f"{_BASIS_PREFIX}: calcite measured-pH route "
            "SI = log10([Ca][HCO3]) + pH - K(T,P,I) (pH assumed valid at "
            f"the stated T/P); {_BASIS_HONESTY}"
        )
        details["ph_used"] = brine.ph
        return ScaleIndexResult("calcite", si, log_iap, k, basis, details)

    raise ValueError(
        "calcite SI needs either co2_mole_fraction_gas (preferred, gas-CO2 "
        "route) or ph on the BrineComposition"
    )


def saturation_indices(
    brine: BrineComposition,
    t_f: float,
    p_psia: float,
    coefficients: Optional[Mapping[str, CorrelationCoefficients]] = None,
) -> dict[str, ScaleIndexResult]:
    """Saturation index per scale family at one (T degF, P psia) state.

    Returns ``{family: ScaleIndexResult}`` for the families in
    :data:`SCALE_FAMILIES`.  ``SI > 0`` means supersaturated (scaling
    tendency); families whose ions are absent return ``si = nan``.
    """
    t_f = finite("t_f", t_f)
    if t_f <= -459.67:
        raise ValueError("t_f must be above absolute zero (-459.67 degF)")
    p_psia = positive("p_psia", p_psia)
    coeffs = dict(DEFAULT_COEFFICIENTS)
    if coefficients:
        coeffs.update(coefficients)
    i_molar = brine.ionic_strength()

    results: dict[str, ScaleIndexResult] = {
        "calcite": _calcite_result(brine, t_f, p_psia, i_molar, coeffs)
    }
    for family, cation in (
        ("gypsum", "ca"),
        ("hemihydrate", "ca"),
        ("anhydrite", "ca"),
        ("barite", "ba"),
        ("celestite", "sr"),
    ):
        results[family] = _sulfate_type_result(
            family, cation, brine, t_f, p_psia, i_molar, coeffs[family]
        )
    results["halite"] = _sulfate_type_result(
        "halite",
        "na",
        brine,
        t_f,
        p_psia,
        i_molar,
        coeffs["halite"],
        anion="cl",
        label="halite (molal basis)",
        molal=True,
    )
    return results


# ---------------------------------------------------------------------------
# SI trending along a T/P path (bottomhole -> wellhead)
# ---------------------------------------------------------------------------


def si_profile(
    brine: BrineComposition,
    tp_profile: Sequence[Tuple[float, float]],
    coefficients: Optional[Mapping[str, CorrelationCoefficients]] = None,
) -> pd.DataFrame:
    """SI trending along a production-string T/P path.

    ``tp_profile`` is an ordered list of ``(t_f, p_psia)`` steps, typically
    bottomhole first and wellhead last.  Returns one row per step with
    columns ``step, t_f, p_psia, si_<family>..., dsi_<family>...`` where
    ``dsi`` is the SI change relative to the first (bottomhole) step.

    The composition is held fixed along the path (no precipitation en
    route); only the thermodynamic driving force is trended.
    """
    steps = list(tp_profile)
    if not steps:
        raise ValueError("tp_profile must contain at least one (t_f, p_psia) step")
    rows = []
    for idx, (t_f, p_psia) in enumerate(steps):
        res = saturation_indices(brine, t_f, p_psia, coefficients)
        row: dict[str, float] = {"step": idx, "t_f": t_f, "p_psia": p_psia}
        for family in SCALE_FAMILIES:
            row[f"si_{family}"] = res[family].si
        rows.append(row)
    df = pd.DataFrame(rows)
    for family in SCALE_FAMILIES:
        df[f"dsi_{family}"] = df[f"si_{family}"] - df[f"si_{family}"].iloc[0]
    return df


# ---------------------------------------------------------------------------
# Brine mixing (waterflood / seawater-injection compatibility)
# ---------------------------------------------------------------------------


def mix_brines(
    brine_a: BrineComposition, brine_b: BrineComposition, fraction_b: float
) -> BrineComposition:
    """Ideal-volumetric mix: ``fraction_b`` of B with ``1 - fraction_b`` of A.

    Documented assumptions: species concentrations (mg/L) and TDS mix
    linearly with volume fraction; hydrogen-ion concentration (10**-pH)
    mixes linearly (an approximation — no carbonate re-speciation); the gas
    CO2 mole fraction mixes linearly when both brines define it, else it is
    dropped.  At every interior fraction the solution density is the
    volume-weighted mean of the two stream densities (each the given value,
    else its own estimate), so solids and water mass are both conserved.  At
    fraction 0 or 1 the result is a copy of the selected stream (its own,
    possibly unset, density) and the zero-weight stream enters no arithmetic.
    Each stream with a nonzero weight must have a finite, positive water
    mass, else ValueError.  No precipitation during mixing is modeled.
    """
    fraction_b = _exact_bounds("fraction_b", fraction_b, 0, 1)
    # Pure endpoints: return the selected stream unchanged, so that a
    # nonfinite value in the unused stream (0 x inf = nan) cannot leak in.
    if fraction_b == 0.0 or fraction_b == 1.0:
        chosen = brine_a if fraction_b == 0.0 else brine_b
        chosen.water_kg_per_l()
        return replace(chosen)
    fa, fb = 1.0 - fraction_b, fraction_b
    kwargs: dict[str, float] = {
        name: fa * getattr(brine_a, name) + fb * getattr(brine_b, name)
        for name in ION_PROPERTIES
    }
    kwargs["tds"] = fa * brine_a.tds_mg_l + fb * brine_b.tds_mg_l
    # Every stream that contributes must hold real water; otherwise a
    # negative water mass would be hidden inside a positive mixed total.
    brine_a.water_kg_per_l()
    brine_b.water_kg_per_l()
    # Volume-weight the two stream densities (ideal volumes, mass conserved).
    # Estimating from the mixed TDS instead would not conserve water, because
    # the correlation is nonlinear in TDS.
    kwargs["density_g_ml"] = (
        fa * brine_a.solution_density_g_ml + fb * brine_b.solution_density_g_ml
    )

    if brine_a.ph is not None and brine_b.ph is not None:
        h_mix = fa * 10.0 ** (-brine_a.ph) + fb * 10.0 ** (-brine_b.ph)
        kwargs["ph"] = -math.log10(h_mix)

    ya, yb = brine_a.co2_mole_fraction_gas, brine_b.co2_mole_fraction_gas
    if ya is not None and yb is not None:
        kwargs["co2_mole_fraction_gas"] = fa * ya + fb * yb

    return BrineComposition(**kwargs)


def mixing_sweep(
    brine_a: BrineComposition,
    brine_b: BrineComposition,
    fractions: Iterable[float],
    t_f: float = 77.0,
    p_psia: float = 14.7,
    coefficients: Optional[Mapping[str, CorrelationCoefficients]] = None,
) -> pd.DataFrame:
    """Mixed-water SI versus mixing fraction of ``brine_b`` at fixed T/P.

    The classic waterflood-compatibility sweep (e.g. barium-rich formation
    water A mixed with sulfate-rich seawater B).  Concentrations mix
    linearly with volume fraction — see :func:`mix_brines` for the full
    assumption list.  Returns columns ``fraction_b, si_<family>...``.
    """
    rows = []
    for f in fractions:
        mixed = mix_brines(brine_a, brine_b, f)
        res = saturation_indices(mixed, t_f, p_psia, coefficients)
        row: dict[str, float] = {"fraction_b": float(f)}
        for family in SCALE_FAMILIES:
            row[f"si_{family}"] = res[family].si
        rows.append(row)
    if not rows:
        raise ValueError("fractions must contain at least one value")
    return pd.DataFrame(rows)
