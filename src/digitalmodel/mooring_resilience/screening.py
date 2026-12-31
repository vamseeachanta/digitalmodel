"""Mooring-system resilience screening.

Composes the existing pre-computed atlases into a single *resilience* view for a
spread-moored unit (FPSO / FPU / floating wind), addressing the lifecycle
themes raised in issue #974: extreme-weather severity, ageing units, foundation
("strong foundations") capacity, and single-line-failure (damaged) redundancy.

For a given mooring configuration + metocean case it reports four checks and a
traffic-light:

1. **Intact tension utilization** -- peak line tension from the
   ``fpso_mooring_full`` atlas vs line MBL, with an ASD safety factor.
2. **Damaged tension utilization** -- one-line-failure peak (intact peak scaled
   by a redistribution factor) vs MBL, with the (lower) damaged safety factor.
3. **Foundation utilization** -- damaged peak vs anchor holding capacity from
   the ``anchor_capacity`` atlas, with a geotechnical safety factor. The atlas
   holds the lower of two suction-caisson uplift mechanisms, not their sum.
4. **Fatigue margin** -- closed-form DNV chain T-N life vs design life
   (screening proxy; the ``mooring_fatigue`` atlas is the higher-fidelity path).

Line factors use ABS April 2022 Section 3/7.7, Table 3, DEC quasi-static:
intact 2.00, one broken line at new equilibrium 1.43. The atlas uses static
equilibrium, and the damaged tension remains a redistribution screening proxy;
foundation 1.5 is an assumed screening factor (see citations registry).
All factors are exposed on :class:`ResilienceFactors`.

Out-of-range atlas queries are not extrapolated -- the check is marked for
escalation (a full on-demand run), mirroring the repo's parametric-query policy.

> Screening tool only. A full mooring analysis (e.g. OrcaFlex) remains the
> document of record.
"""

from __future__ import annotations

import math
import warnings
from dataclasses import dataclass, field
from pathlib import Path
from typing import Optional

from digitalmodel.common.validate import finite, non_negative, positive
from digitalmodel.parametric.atlas import Atlas
from digitalmodel.parametric.query import DEFAULT_ATLAS_ROOT
from digitalmodel.common.limits import within_limit


@dataclass(frozen=True)
class MooringConfig:
    n_lines: int
    mbl_kN: float              # minimum breaking load per line
    line_area_mm2: float       # nominal steel area (chain) for fatigue stress
    anchor_diameter_m: float   # suction anchor diameter
    anchor_length_m: float     # suction anchor skirt length
    soil_su_kpa: float         # undrained shear strength
    water_depth_m: float


@dataclass(frozen=True)
class Metocean:
    Hs: float   # significant wave height [m]
    Tp: float   # peak period [s]


@dataclass(frozen=True)
class ResilienceFactors:
    fos_intact: float = 2.00       # ABS DEC quasi-static, intact
    fos_damaged: float = 1.43      # ABS DEC quasi-static, damaged new equilibrium
    fos_foundation: float = 1.5    # geotechnical SF, assumed (see citations registry)
    redistribution: float = 1.30   # damaged/intact peak-tension ratio (spread)
    design_life_years: float = 25.0
    annual_cycles: float = 3.15e6  # ~1 wave cycle / 10 s over a year
    # Dynamic tension range scales with sea state: dT = k * Hs (screening proxy).
    dyn_tension_per_Hs_kN: float = 45.0
    # Studless chain T-N, DNVGL-OS-E301 (July 2018) Ch.2 Sec.2 [6.2.1],
    # Table 4: N = a_D * S^-m (S in MPa), the curve of
    # mooring_fatigue.curves "DNVGL-OS-E301:studless_chain" (PRO-108).
    sn_a_D: float = 6.0e10
    sn_m: float = 3.0
    # Chain condition, 1 (as new) to 7 (severe corrosion), on the scale of Lone
    # et al. Grade 1 leaves sn_a_D unchanged; see chain_corrosion_life_factor.
    chain_corrosion_grade: float = 1.0


@dataclass(frozen=True)
class ResilienceResult:
    t_intact_kN: float
    t_damaged_kN: float
    util_intact: float
    util_damaged: float
    foundation_capacity_kN: float
    util_foundation: float
    fatigue_life_years: float
    fatigue_margin: float
    governing_util: float
    light: str                 # GREEN | AMBER | RED | ESCALATE
    notes: list[str] = field(default_factory=list)


def _atlas(atlas_root: Path | str | None, basename: str) -> Atlas:
    root = Path(atlas_root) if atlas_root is not None else DEFAULT_ATLAS_ROOT
    return Atlas.load(root, basename)


def intact_tension_kN(cfg: MooringConfig, met: Metocean,
                      atlas_root: Path | str | None = None):
    """Peak intact line tension [kN] from the fpso_mooring_full atlas.

    Returns (value_kN_or_nan, in_range, reason).
    """
    lines = finite("n_lines", cfg.n_lines)
    if not lines.is_integer() or lines < 2:
        raise ValueError("n_lines must be an integer of at least two for one broken line")
    # parametric.generate._FPSO_REF_MOORING fixes this count outside the grid axes.
    if lines != 8:
        return math.nan, False, f"n_lines={lines:g} outside the eight-line reference spread"
    a = _atlas(atlas_root, "fpso_mooring_full")
    p = a.predict({"Hs": met.Hs, "Tp": met.Tp, "water_depth_m": cfg.water_depth_m})
    val = p.value / 1000.0 if p.in_range else math.nan  # N -> kN
    return val, p.in_range, p.reason


def foundation_capacity_kN(cfg: MooringConfig, atlas_root: Path | str | None = None):
    """Anchor holding capacity [kN] from the anchor_capacity atlas.

    Returns (value_kN_or_nan, in_range, reason).
    """
    a = _atlas(atlas_root, "anchor_capacity")
    p = a.predict({"diameter_m": cfg.anchor_diameter_m,
                   "length_m": cfg.anchor_length_m,
                   "su_kpa": cfg.soil_su_kpa})
    return (p.value if p.in_range else math.nan), p.in_range, p.reason


#: Reduction of log10(a_D) per corrosion grade: Lone et al. (2022), "Analysis of
#: S-N data for new and corroded mooring chains at varying mean load levels using
#: a hierarchical model", engrXiv 2377, Table 4 base case (154 tests, m = 3).
CHAIN_CORROSION_LOG_A_PER_GRADE = 0.0977


def chain_corrosion_life_factor(grade: float) -> float:
    """Factor on the chain T-N intercept (and life) for corrosion ``grade``.

    ``10**(-0.0977 (grade - 1))``: 1.0 as new, 0.41 at grade 5, 0.26 at grade 7.
    The E301 studless curve has no such term. The mean load stays at the 20 %
    MBL reference of that curve.
    """
    grade = finite("chain_corrosion_grade", grade)
    if not 1.0 <= grade <= 7.0:
        raise ValueError("chain corrosion grade must be between 1 and 7")
    return 10.0 ** (-CHAIN_CORROSION_LOG_A_PER_GRADE * (grade - 1.0))


def _fatigue_life_years(met: Metocean, cfg: MooringConfig,
                        f: ResilienceFactors) -> float:
    """Closed-form DNVGL-OS-E301 (July 2018) studless chain T-N screening life [years].

    Fatigue is driven by the *dynamic* tension range (taken proportional to Hs),
    not the static peak -- a constant-amplitude rainflow-equivalent proxy.
    """
    hs = non_negative("Hs", met.Hs)
    area = positive("line_area_mm2", cfg.line_area_mm2)
    cycles = positive("annual_cycles", f.annual_cycles)
    tension_range_kN = positive("dyn_tension_per_Hs_kN", f.dyn_tension_per_Hs_kN) * hs
    stress_range_MPa = (tension_range_kN * 1e3) / area  # kN->N / mm^2
    if stress_range_MPa <= 0:
        return math.inf
    a_d = positive("sn_a_D", f.sn_a_D) * chain_corrosion_life_factor(f.chain_corrosion_grade)
    slope = positive("sn_m", f.sn_m)
    n_allow = a_d * stress_range_MPa ** (-slope)
    annual_damage = cycles / n_allow
    return math.inf if annual_damage <= 0 else 1.0 / annual_damage


def _traffic_light(gov_util: float, fatigue_margin: float,
                   escalate: bool) -> str:
    if escalate:
        return "ESCALATE"
    if not within_limit(gov_util, 1.0) or not within_limit(1.0, fatigue_margin):
        return "RED"
    if gov_util > 0.8 or fatigue_margin < 2.0:
        return "AMBER"
    return "GREEN"


def _at_least_one(name: str, value: object) -> float:
    number = finite(name, value)
    if number < 1.0:
        raise ValueError(f"{name} must be at least 1.0, got {value!r}")
    return number


def _check_inputs(cfg: MooringConfig, f: ResilienceFactors) -> tuple[float, ResilienceFactors]:
    """Refuse inputs that would turn a utilisation or fatigue margin into a false GREEN.

    A non-positive or NaN MBL gives a negative or dropped utilisation, a safety
    factor or redistribution ratio below 1 relaxes the check, and a NaN or
    negative T-N parameter gives an infinite fatigue margin.
    """
    if not isinstance(f, ResilienceFactors):
        raise TypeError("factors must be ResilienceFactors or None")
    mbl = positive("mbl_kN", cfg.mbl_kN)
    values = {}
    for name in ("fos_intact", "fos_damaged", "fos_foundation", "redistribution"):
        values[name] = _at_least_one(name, getattr(f, name))
    for name in ("design_life_years", "dyn_tension_per_Hs_kN", "sn_a_D", "sn_m", "annual_cycles"):
        values[name] = positive(name, getattr(f, name))
    values["chain_corrosion_grade"] = finite("chain_corrosion_grade", f.chain_corrosion_grade)
    return mbl, ResilienceFactors(**values)


def assess(cfg: MooringConfig, met: Metocean,
           factors: ResilienceFactors | None = None,
           atlas_root: Path | str | None = None) -> ResilienceResult:
    """Full resilience screening for one config + metocean case.

    One broken line requires at least two lines. Only the eight-line
    reference spread has atlas coverage. Other counts escalate.

    Raises ``ValueError`` or ``TypeError`` for a missing, non-finite, boolean or
    non-positive MBL, a safety factor or redistribution ratio below 1, or a
    non-positive design life, dynamic tension coefficient or T-N parameter.
    """
    mbl, f = _check_inputs(cfg, ResilienceFactors() if factors is None else factors)
    notes: list[str] = []

    t_intact, intact_ok, intact_reason = intact_tension_kN(cfg, met, atlas_root)
    cap, cap_ok, cap_reason = foundation_capacity_kN(cfg, atlas_root)

    escalate = not (intact_ok and cap_ok)
    if not intact_ok:
        notes.append(f"tension atlas out of range: {intact_reason}")
    if not cap_ok:
        notes.append(f"anchor-capacity atlas out of range: {cap_reason}")

    if f.chain_corrosion_grade > 1.0:
        notes.append(
            f"chain corrosion grade {f.chain_corrosion_grade:g}: fatigue life x "
            f"{chain_corrosion_life_factor(f.chain_corrosion_grade):.2f}"
        )
    else:
        notes.append("fatigue margin is for new chain (corrosion grade 1)")

    t_damaged = t_intact * f.redistribution if intact_ok else math.nan

    util_intact = (f.fos_intact * t_intact / mbl) if intact_ok else math.nan
    util_damaged = (f.fos_damaged * t_damaged / mbl) if intact_ok else math.nan
    util_found = (f.fos_foundation * t_damaged / cap) if (intact_ok and cap_ok) else math.nan

    life = _fatigue_life_years(met, cfg, f) if intact_ok else math.nan
    margin = (life / f.design_life_years) if intact_ok else math.nan
    if intact_ok and math.isnan(margin):
        raise ValueError("fatigue margin is NaN for an in-range case; check the T-N inputs")

    finite_utils = [u for u in (util_intact, util_damaged, util_found) if not math.isnan(u)]
    gov = max(finite_utils) if finite_utils else math.nan

    light = _traffic_light(gov if not math.isnan(gov) else 0.0,
                           margin if not math.isnan(margin) else math.inf,
                           escalate)

    return ResilienceResult(
        t_intact_kN=t_intact, t_damaged_kN=t_damaged,
        util_intact=util_intact, util_damaged=util_damaged,
        foundation_capacity_kN=cap, util_foundation=util_found,
        fatigue_life_years=life, fatigue_margin=margin,
        governing_util=gov, light=light, notes=notes,
    )


_CITATION_WARNED = False


def safety_factor_citations(repo_root: Optional[Path] = None) -> dict:
    """Return ``{"intact", "damaged", "foundation"}`` CitedValues for the mooring
    safety factors: ABS quasi-static line factors and DNV anchor screening.

    The values match :class:`ResilienceFactors` (``fos_intact`` / ``fos_damaged``
    / ``fos_foundation``). In standalone mode (no resolvable wiki page) it degrades
    gracefully: emits a one-shot warning and returns ``{}`` rather than failing —
    mirroring ``offshore_container.factor_citations``. Where the wiki resolves, a
    missing or mismatched page fails closed (raises).
    """
    global _CITATION_WARNED
    from digitalmodel.citations.registry import (
        MooringCondition,
        get_anchor_safety_factor,
        get_mooring_safety_factor,
    )
    from digitalmodel.citations.schema import CitationResolutionError

    try:
        return {
            "intact": get_mooring_safety_factor(
                MooringCondition.INTACT_QUASI_STATIC, repo_root=repo_root),
            "damaged": get_mooring_safety_factor(
                MooringCondition.DAMAGED_QUASI_STATIC, repo_root=repo_root),
            "foundation": get_anchor_safety_factor(repo_root=repo_root),
        }
    except CitationResolutionError as exc:
        if not _CITATION_WARNED:
            warnings.warn(
                "ABS/DNV mooring citations unavailable (standalone mode): "
                f"{exc}. Configure LLM_WIKI_PATH to enable calc citations.",
                RuntimeWarning, stacklevel=2,
            )
            _CITATION_WARNED = True
        return {}
