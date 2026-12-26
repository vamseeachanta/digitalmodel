"""One-compartment pharmacokinetics and safety-margin screening gates (#8067).

Educational screening calculations only. They are not medical, clinical or
regulatory advice, they do not select a dose for any person, and no patient or
client data belongs in them. Published reference compounds, published animal
figures and the caller's own parameters only.

Scope of this slice: parts 2 and 3 of the issue, the one-compartment
pharmacokinetic screen and the safety-margin screen. Part 1, the compound
property screen, needs RDKit, which is a new dependency, so it is left out.

Method
* One compartment, first-order elimination, input treated as instantaneous
  (intravenous bolus or an absorption phase fast against the half-life; a
  first-order absorption rate constant is not modelled, so Cmax of an oral dose
  with slow absorption is overstated: that case is not established here).
  k = CL/V; t_half = ln2/k; single dose AUC(0-inf) = F D / CL;
  steady state over one interval tau: AUC = F D / CL, Cav = F D /(CL tau),
  accumulation R = 1/(1 - exp(-k tau)), Cmax = (F D / V) R, Cmin = Cmax exp(-k tau).
  Time to a fraction of steady state: n half-lives for 1 - 2^-n, so 90 % takes
  log2(10) half-lives. Standard one-compartment relations (Gibaldi and Perrier,
  Pharmacokinetics, 2nd ed., 1982, chapters 1 and 3).
* Allometry: a parameter scales as W^b. Clearance b = 0.75 and volume b = 1.0
  are the conventional exponents (West, Brown and Enquist, Science 276, 122,
  1997, for the 3/4 scaling of metabolic rate). A species-specific exponent is
  the caller's to give; the projection is a screen, not an observed value.
* Human equivalent dose: US FDA, "Estimating the Maximum Safe Starting Dose in
  Initial Clinical Trials for Therapeutics in Adult Healthy Volunteers" (CDER,
  July 2005), Table 1 and its body-surface-area basis. HED = animal dose x
  (Km animal / Km human); Table 1 also gives a divisor per species, returned
  alongside. MRSD = HED of the most sensitive species / safety factor, the
  guidance's default factor being 10. ICH M3(R2) section 1.3 and 2.1 set the
  nonclinical studies that support a first-in-human dose; this screen does not
  judge whether they exist.

The caller supplies clearance, volume, bioavailability and the NOAEL. Nothing
about a specific compound is built in.
"""

from __future__ import annotations

import math
from numbers import Real
from typing import Any

# US FDA (2005) Table 1: Km = body weight [kg] / body surface area [m2], and the
# divisor the table gives to convert an animal mg/kg dose to the HED.
FDA_2005_SPECIES: dict[str, tuple[float, float, float]] = {
    # species: (Km, HED divisor, reference body weight [kg])
    "human": (37.0, 1.0, 60.0),
    "mouse": (3.0, 12.3, 0.020),
    "hamster": (5.0, 7.4, 0.080),
    "rat": (6.0, 6.2, 0.150),
    "ferret": (7.0, 5.3, 0.300),
    "guinea_pig": (8.0, 4.6, 0.400),
    "rabbit": (12.0, 3.1, 1.8),
    "dog": (20.0, 1.8, 10.0),
    "monkey": (12.0, 3.1, 3.0),
    "marmoset": (6.0, 6.2, 0.350),
    "squirrel_monkey": (7.0, 5.3, 0.600),
    "baboon": (20.0, 1.8, 12.0),
    "micro_pig": (27.0, 1.4, 20.0),
    "mini_pig": (35.0, 1.1, 40.0),
}
HUMAN_REFERENCE_WEIGHT_KG = 60.0  # FDA 2005 Table 1 reference adult
DEFAULT_SAFETY_FACTOR = 10.0  # FDA 2005: default factor on the HED for the MRSD
CLEARANCE_EXPONENT = 0.75
VOLUME_EXPONENT = 1.0

SCREENING_NOTICE = (
    "Screening result only, for study design and triage. It is not medical, clinical "
    "or regulatory advice, it does not select a dose for any person, and the "
    "nonclinical package required by ICH M3(R2) is not judged here."
)
PK_REFERENCES = (
    "One-compartment model with first-order elimination and instantaneous input: "
    "k = CL/V, t_half = ln2/k, AUC = F D/CL, R = 1/(1 - exp(-k tau)) "
    "(Gibaldi and Perrier, Pharmacokinetics, 2nd ed., 1982, ch. 1 and 3)",
    "Allometric scaling of clearance as W^0.75 and volume as W^1.0 "
    "(West, Brown and Enquist, Science 276 (1997) 122-126, for 3/4-power metabolic scaling)",
)
HED_REFERENCES = (
    "US FDA CDER, Estimating the Maximum Safe Starting Dose in Initial Clinical Trials "
    "for Therapeutics in Adult Healthy Volunteers (July 2005), Table 1: HED = animal "
    "dose x (Km animal / Km human), Km = body weight / body surface area; MRSD = HED of "
    "the most sensitive species / safety factor, default 10",
    "ICH M3(R2) sections 1.3 and 2.1: the nonclinical studies that support a "
    "first-in-human dose (cited for scope; no study is assessed here)",
)


def _real(name: str, value: Any, *, positive: bool = False, non_negative: bool = False) -> float:
    if isinstance(value, bool) or not isinstance(value, Real):
        raise TypeError(f"{name} must be a real number, got {value!r}")
    try:
        x = float(value)
    except OverflowError:
        raise ValueError(f"{name} must be finite") from None
    if not math.isfinite(x):
        raise ValueError(f"{name} must be finite, got {value!r}")
    if positive and x <= 0.0:
        raise ValueError(f"{name} must be above zero, got {value!r}")
    if non_negative and x < 0.0:
        raise ValueError(f"{name} must be zero or more, got {value!r}")
    return x


def _species(name: Any) -> str:
    if not isinstance(name, str):
        raise TypeError(f"species must be a string, got {name!r}")
    key = name.strip().lower().replace(" ", "_").replace("-", "_")
    if key not in FDA_2005_SPECIES:
        raise ValueError(
            f"species {name!r} is not in FDA 2005 Table 1: " + ", ".join(FDA_2005_SPECIES)
        )
    return key


def allometric_scale(
    value: float, from_weight_kg: float, to_weight_kg: float, *, exponent: float = CLEARANCE_EXPONENT
) -> float:
    """Scale a parameter between body weights as value x (W_to/W_from)^exponent."""
    v = _real("value", value, non_negative=True)
    w_from = _real("from_weight_kg", from_weight_kg, positive=True)
    w_to = _real("to_weight_kg", to_weight_kg, positive=True)
    b = _real("exponent", exponent)
    return v * (w_to / w_from) ** b


def human_equivalent_dose(
    animal_dose_mg_per_kg_per_day: float, species: str
) -> dict[str, Any]:
    """FDA 2005 Table 1 human equivalent dose of an animal mg/kg/day dose."""
    dose = _real("animal_dose_mg_per_kg_per_day", animal_dose_mg_per_kg_per_day, positive=True)
    key = _species(species)
    if key == "human":
        raise ValueError("species must be a nonclinical species, not human")
    km_a, divisor, weight = FDA_2005_SPECIES[key]
    km_h = FDA_2005_SPECIES["human"][0]
    return {
        "species": key,
        "animal_dose_mg_per_kg_per_day": dose,
        "km_animal": km_a,
        "km_human": km_h,
        "animal_reference_weight_kg": weight,
        "hed_mg_per_kg_per_day": dose * km_a / km_h,
        "hed_by_table_divisor_mg_per_kg_per_day": dose / divisor,
        "table_divisor": divisor,
        "basis": "body surface area, FDA 2005 Table 1",
    }


def pk_one_compartment_screen(
    dose_mg: float,
    clearance_l_per_h: float,
    volume_l: float,
    bioavailability: float,
    interval_h: float,
    body_weight_kg: float,
    species: str,
) -> dict[str, Any]:
    """Half-life, steady-state exposure and a human projection by allometry."""
    dose = _real("dose_mg", dose_mg, positive=True)
    cl = _real("clearance_l_per_h", clearance_l_per_h, positive=True)
    v = _real("volume_l", volume_l, positive=True)
    f = _real("bioavailability", bioavailability, positive=True)
    tau = _real("interval_h", interval_h, positive=True)
    w = _real("body_weight_kg", body_weight_kg, positive=True)
    key = _species(species)
    if f > 1.0:
        raise ValueError("bioavailability must be 1.0 or less")

    k = cl / v
    t_half = math.log(2.0) / k
    c0 = f * dose / v
    decay = math.exp(-k * tau)
    ratio = 1.0 / (1.0 - decay) if decay < 1.0 else math.inf
    auc = f * dose / cl

    warnings = [
        "input is treated as instantaneous: a first-order absorption rate constant is not "
        "modelled, so Cmax of a slowly absorbed oral dose is overstated",
    ]
    if ratio < 1.05:
        warnings.append(f"interval is {tau / t_half:.1f} half-lives: no useful accumulation")
    if ratio > 5.0:
        warnings.append(f"accumulation ratio {ratio:.1f}: the interval is short against the "
                        "half-life, confirm the steady-state assumption")
    if key == "human":
        projection = None
    else:
        projection = {
            "human_body_weight_kg": HUMAN_REFERENCE_WEIGHT_KG,
            "clearance_l_per_h": allometric_scale(
                cl, w, HUMAN_REFERENCE_WEIGHT_KG, exponent=CLEARANCE_EXPONENT),
            "volume_l": allometric_scale(
                v, w, HUMAN_REFERENCE_WEIGHT_KG, exponent=VOLUME_EXPONENT),
            "clearance_exponent": CLEARANCE_EXPONENT,
            "volume_exponent": VOLUME_EXPONENT,
            "note": "simple allometry on body weight; no species-specific correction, protein "
                    "binding or in-vitro to in-vivo extrapolation is applied",
        }

    return {
        "species": key,
        "dose_mg": dose,
        "dose_mg_per_kg": dose / w,
        "elimination_rate_constant_per_h": k,
        "half_life_h": t_half,
        "interval_half_lives": tau / t_half,
        "accumulation_ratio": ratio,
        "cmax_first_dose_mg_per_l": c0,
        "cmax_ss_mg_per_l": c0 * ratio,
        "cmin_ss_mg_per_l": c0 * ratio * decay,
        "c_average_ss_mg_per_l": auc / tau,
        "auc_single_dose_mg_h_per_l": auc,
        "auc_tau_ss_mg_h_per_l": auc,
        "time_to_90_percent_steady_state_h": t_half * math.log2(10.0),
        "human_projection": projection,
        "screening_notice": SCREENING_NOTICE,
        "review": [],
        "warnings": warnings,
        "method_references": list(PK_REFERENCES),
    }


def safety_margin_screen(
    noael_mg_per_kg_per_day: float,
    species: str,
    projected_human_exposure_mg_per_kg_per_day: float,
    *,
    safety_factor: float = DEFAULT_SAFETY_FACTOR,
) -> dict[str, Any]:
    """Human equivalent dose, safety margin and the FDA 2005 starting-dose band."""
    noael = _real("noael_mg_per_kg_per_day", noael_mg_per_kg_per_day, positive=True)
    exposure = _real(
        "projected_human_exposure_mg_per_kg_per_day",
        projected_human_exposure_mg_per_kg_per_day, positive=True)
    factor = _real("safety_factor", safety_factor, positive=True)
    hed = human_equivalent_dose(noael, species)
    hed_value = hed["hed_mg_per_kg_per_day"]
    margin = hed_value / exposure
    mrsd = hed_value / factor

    warnings = [
        "one species only: the FDA 2005 MRSD uses the HED of the most sensitive relevant "
        "species, so run every species of the package through this screen and take the lowest",
    ]
    if factor != DEFAULT_SAFETY_FACTOR:
        warnings.append(f"safety factor {factor:g} replaces the guidance default of "
                        f"{DEFAULT_SAFETY_FACTOR:g}; state the reason in the submission")
    if margin < DEFAULT_SAFETY_FACTOR:
        warnings.append(f"safety margin {margin:.2f} is below 10 on the HED of this species")
    return {
        "species": hed["species"],
        "noael_mg_per_kg_per_day": noael,
        "hed_mg_per_kg_per_day": hed_value,
        "hed_by_table_divisor_mg_per_kg_per_day": hed["hed_by_table_divisor_mg_per_kg_per_day"],
        "projected_human_exposure_mg_per_kg_per_day": exposure,
        "safety_margin": margin,
        "margin_at_or_above_10": margin >= DEFAULT_SAFETY_FACTOR,
        "safety_factor": factor,
        "mrsd_mg_per_kg_per_day": mrsd,
        "mrsd_mg_per_60_kg_adult": mrsd * HUMAN_REFERENCE_WEIGHT_KG,
        "pharmacologically_active_dose_check": "not established: the PAD is not computed here; "
                                               "FDA 2005 lowers the MRSD where the PAD is lower",
        "screening_notice": SCREENING_NOTICE,
        "review": [],
        "warnings": warnings,
        "method_references": list(HED_REFERENCES),
    }
