"""Small-motion surge, line strength and studless chain tension fatigue.

Use independent design loads and cycle ranges for the criteria. The surge
oscillator omits line dynamics. See docs/domains/mooring/mooring-analysis-literature.md
for edition-specific assumptions and the definitions of the input strengths.
"""

from collections.abc import Iterable
from dataclasses import dataclass
from decimal import Decimal
from math import atan2, fsum, hypot, pi, sqrt
from typing import Literal

import numpy as np

from digitalmodel.common.validate import finite, non_negative, positive
from digitalmodel.common.limits import within_limit

from .models import ConditionType


@dataclass(frozen=True)
class SurgeResponse:
    """Steady response to a cosine force, with positive phase lag."""

    amplitude_m: float
    lag_rad: float
    natural_period_s: float


def harmonic_surge(
    *,
    stiffness_kn_m: float,
    effective_mass_t: float,
    damping_ratio: float,
    force_amplitude_kn: float,
    omega_rad_s: float,
) -> SurgeResponse:
    """Linearize at equilibrium using the surge tangent and mass including added mass.

    Single-degree-of-freedom forced oscillator (MIT, §1.4.5, Steady-state
    solutions to forced harmonic motion). Positive damping is required.
    The zero-frequency case returns the static displacement.
    """
    k = positive("stiffness_kn_m", stiffness_kn_m)
    mass = positive("effective_mass_t", effective_mass_t)
    zeta = positive("damping_ratio", damping_ratio)
    force = non_negative("force_amplitude_kn", force_amplitude_kn)
    omega = non_negative("omega_rad_s", omega_rad_s)
    natural = sqrt(k / mass)  # 1 tonne m/s² = 1 kN
    ratio = omega / natural
    real = 1 - ratio**2
    loss = 2 * zeta * ratio
    return SurgeResponse(
        force / k / hypot(real, loss), atan2(loss, real), 2 * pi / natural
    )


@dataclass(frozen=True)
class StrengthScreen:
    """Required strength boundary, ratio to supplied strength and criterion outcome."""

    required_capacity_kn: float
    utilization: float
    passes: bool
    basis: str


def api_2sk_strength(
    *,
    max_tension_kn: float,
    mbs_kn: float,
    condition: ConditionType,
    analysis: Literal["quasi-static", "dynamic"],
) -> StrengthScreen:
    """API RP 2SK, third edition (2005), §7.2, Table 5. Use a case-specific maximum.

    Supply the applicable component minimum breaking strength (MBS).
    The tabulated percentages govern, avoiding rounded reciprocal factors.
    """
    limits = {
        (ConditionType.INTACT, "quasi-static"): 50,
        (ConditionType.INTACT, "dynamic"): 60,
        (ConditionType.DAMAGED, "quasi-static"): 70,
        (ConditionType.DAMAGED, "dynamic"): 80,
    }
    if (condition, analysis) not in limits:
        raise ValueError(
            "Expected intact or damaged condition and quasi-static or dynamic analysis"
        )
    limit = limits[condition, analysis]
    # Compare the decimal input values before converting results to floats.
    # Binary products can reverse an equality decision at either code limit.
    tension = Decimal(str(non_negative("max_tension_kn", max_tension_kn)))
    mbs = Decimal(str(positive("mbs_kn", mbs_kn)))
    required = 100 * tension / limit
    basis = (
        f"API RP 2SK (2005) §7.2 Table 5, {condition.value}, {analysis}, {limit}% MBS"
    )
    return StrengthScreen(
        float(required), float(required / mbs), within_limit(required, mbs), basis
    )


def dnv_e301_strength(
    *,
    pretension_kn: float,
    environmental_tension_kn: float,
    capacity_kn: float,
    consequence_class: Literal[1, 2],
    limit_state: Literal["ULS", "ALS"],
) -> StrengthScreen:
    """DNV-OS-E301 (July 2021), Ch.2 Sec.2 [4.2–4.3], Tables 1–2.

    Permanent redundant systems, time-domain rows only. Supply characteristic
    environmental tension excluding pretension, and characteristic capacity.
    Capacity must strictly exceed the returned factored demand.
    """
    factors = {
        ("ULS", 1): ("1.20", "1.45"),
        ("ULS", 2): ("1.20", "1.90"),
        ("ALS", 1): ("1.00", "1.10"),
        ("ALS", 2): ("1.00", "1.45"),
    }
    key = (limit_state, consequence_class)
    if isinstance(consequence_class, (bool, np.bool_)) or key not in factors:
        raise ValueError("Expected ULS or ALS and consequence class 1 or 2")
    g_pret, g_env = map(Decimal, factors[key])
    pret = Decimal(str(non_negative("pretension_kn", pretension_kn)))
    env = Decimal(
        str(non_negative("environmental_tension_kn", environmental_tension_kn))
    )
    capacity = Decimal(str(positive("capacity_kn", capacity_kn)))
    demand = g_pret * pret + g_env * env
    table = 1 if limit_state == "ULS" else 2
    basis = (
        f"DNV-OS-E301 (2021-07) Ch.2 Sec.2 Table {table}, permanent, time domain, "
        f"{limit_state}, CC{consequence_class}, factors {g_pret:.2f}/{g_env:.2f}"
    )
    return StrengthScreen(
        float(demand), float(demand / capacity),
        # Strict: the design equation requires capacity above the factored demand.
        not within_limit(capacity, demand), basis
    )


_E301_2010_FACTORS = {
    # (limit state, consequence class, analysis): (gamma_mean, gamma_dyn);
    # quasi-static rows have one factor on the total tension.
    ("ULS", 1, "dynamic"): ("1.10", "1.50"),
    ("ULS", 2, "dynamic"): ("1.40", "2.10"),
    ("ULS", 1, "quasi-static"): ("1.70", "1.70"),
    ("ULS", 2, "quasi-static"): ("2.50", "2.50"),
    ("ALS", 1, "dynamic"): ("1.00", "1.10"),
    ("ALS", 2, "dynamic"): ("1.00", "1.25"),
    ("ALS", 1, "quasi-static"): ("1.10", "1.10"),
    ("ALS", 2, "quasi-static"): ("1.35", "1.35"),
}


def dnv_e301_2010_strength(
    *,
    mean_tension_kn: float,
    dynamic_tension_kn: float,
    consequence_class: Literal[1, 2],
    limit_state: Literal["ULS", "ALS"],
    analysis: Literal["quasi-static", "dynamic"],
    mbs_kn: float | None = None,
    characteristic_capacity_kn: float | None = None,
) -> StrengthScreen:
    """DNV-OS-E301 (October 2010), Ch.2 Sec.2 D200 and D300, Tables D1 and D2.

    Supply the characteristic mean and dynamic tensions of the line; with
    quasi-static analysis the single factor acts on their sum. In consequence
    class 1 with dynamic analysis, a mean tension above 2/3 of the dynamic
    tension takes 1.3 on both parts (D202). Give exactly one capacity: the
    minimum breaking strength of new components without strength statistics,
    taken as Sc = 0.95 Smbs (C203), or a characteristic capacity from C202.
    The returned required capacity is in the same terms: required MBS, or
    required Sc. Not covered: the 1.2 increase for systems without redundancy
    (D203). Equality passes: the D201 design equation is
    S_C - T_C-mean gamma_mean - T_C-dyn gamma_dyn >= 0 (October 2010, p. 45, public
    copy at rules.dnv.com; the same in October 2008, amended October 2009, p. 33).
    """
    key = (limit_state, consequence_class, analysis)
    if isinstance(consequence_class, (bool, np.bool_)) or key not in _E301_2010_FACTORS:
        raise ValueError(
            "Expected ULS or ALS, consequence class 1 or 2, and quasi-static or "
            "dynamic analysis"
        )
    if (mbs_kn is None) == (characteristic_capacity_kn is None):
        raise ValueError("give exactly one of mbs_kn and characteristic_capacity_kn")
    mean = Decimal(str(non_negative("mean_tension_kn", mean_tension_kn)))
    dyn = Decimal(str(non_negative("dynamic_tension_kn", dynamic_tension_kn)))
    g_mean, g_dyn = map(Decimal, _E301_2010_FACTORS[key])
    clause = "Table D1" if limit_state == "ULS" else "Table D2"
    if key == ("ULS", 1, "dynamic") and 3 * mean > 2 * dyn:
        g_mean = g_dyn = Decimal("1.3")
        clause = "D202"
    demand = g_mean * mean + g_dyn * dyn
    if mbs_kn is not None:
        reduction = Decimal("0.95")
        supplied = Decimal(str(positive("mbs_kn", mbs_kn)))
        capacity_basis = "Sc = 0.95 Smbs (C203), required MBS"
    else:
        reduction = Decimal(1)
        supplied = Decimal(
            str(positive("characteristic_capacity_kn", characteristic_capacity_kn))
        )
        capacity_basis = "characteristic capacity (C202)"
    required = demand / reduction
    basis = (
        f"DNV-OS-E301 (2010-10) Ch.2 Sec.2 {clause}, {limit_state}, "
        f"CC{consequence_class}, {analysis}, factors {g_mean:.2f}/{g_dyn:.2f}; "
        f"{capacity_basis}"
    )
    return StrengthScreen(
        float(required), float(required / supplied),
        # D201: the limit is included (>= 0), so equality passes (#5703).
        within_limit(required, supplied), basis
    )


# Both common studless link curves have slope 3. Each bin contains
# (peak-to-trough tension range in kN, cycles in the exposure period).
CycleBins = Iterable[tuple[float, float]]


def _cubic_damage(bins: CycleBins, scale_kn: float, intercept: float) -> float:
    contributions = []
    for tension_range, cycles in bins:
        normalized = non_negative("tension range (kN)", tension_range) / scale_kn
        contributions.append(non_negative("cycles", cycles) * normalized**3 / intercept)
    if not contributions:
        raise ValueError("At least one tension range bin is required")
    return finite("Miner damage", fsum(contributions))


def api_studless_damage(bins: CycleBins, *, orq_mbs_kn: float) -> float:
    """API RP 2SK (2005) §6.2.1, Eq. 6.2 and Table 3, unfactored T-N damage.

    The reference strength is the same-size ORQ common link MBS, even
    for higher grades covered by this curve. Use dynamic or measured ranges.
    """
    return _cubic_damage(bins, positive("orq_mbs_kn", orq_mbs_kn), 316.0)


def dnv_studless_damage(bins: CycleBins, *, fatigue_diameter_mm: float) -> float:
    """DNV-OS-E301 (2021-07) Ch.2 Sec.2 [6.1–6.4], Table 4, seawater S-N damage.

    Supply diameter after half the corrosion allowance. The two legs share
    the force. Excludes out-of-plane bending and the fatigue safety factor.
    """
    diameter = positive("fatigue_diameter_mm", fatigue_diameter_mm)
    area_mm2 = pi * diameter**2 / 2
    return _cubic_damage(bins, area_mm2 / 1000, 6.0e10)
