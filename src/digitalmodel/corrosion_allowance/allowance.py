"""Corrosion-allowance rules across codes, and the reference-case spread.

Carbon / C-Mn steel. The kinds of rule that appear across the codes:

* ``rate``           allowance = rate x (design life - coating credit);
* ``minimum``        a fixed minimum allowance (DNV-OS-F101 internal and
                     riser C-Mn);
* ``fixed``          a fixed allowance stated by the code (zero external
                     allowance under CP);
* ``norsok splash``  NORSOK M-001 4.3.4 for structures: at least 5 mm with
                     thin coating, and above 17.5 years (life - X) x 0.4 mm,
                     X = 5 (thin) or 10 (thick) years;
* ``not prescribed`` the code adds no number; the operator sets it
                     (API RP 1111, ASME B31.4, ASME B31.8).

NORSOK M-001's 10 mm maximum for submarine pipelines is applied to pipeline
and riser rows as a check (``above_norsok_max``), not as a rule that sets the
allowance.

Values come from ``data/corrosion_basis_register.yml``. Each row reports its
entry's ``clause_status`` (``confirmed`` or ``to verify``).

Reference case (issue #5003): 12 in pipe (OD 323.9 mm), 12.7 mm wall,
25-year design life, splash zone and submerged.
"""

from __future__ import annotations

import math
from dataclasses import dataclass

from digitalmodel.common.validate import finite
from digitalmodel.corrosion_allowance.sources import load_register

ZONES = ("splash", "submerged_cp", "submerged_free", "internal")
SERVICES = ("pipeline", "riser", "structure", "mooring_chain")
REFERENCE_CASE = {"outer_diameter_mm": 323.9, "wall_mm": 12.7, "design_life_yr": 25.0}
NORSOK_MAX_KEY = "norsok.ca.cs_max"
NORSOK_MAX_SERVICES = ("pipeline", "riser")


@dataclass(frozen=True)
class AllowanceBasis:
    code: str
    kind: str  # rate / minimum / fixed / norsok splash / not prescribed
    key: str  # register key holding the rate, minimum or treatment
    note: str = ""
    coating: str = ""  # thin / thick, norsok splash only


_F101_RISER_SPLASH = AllowanceBasis("DNV-OS-F101", "minimum", "f101.ca.riser_splash_min",
                                    "C-Mn riser, safety class Medium and High; no rate given")
_F101_CP = AllowanceBasis("DNV-OS-F101", "fixed", "f101.ca.external_submerged_cp",
                          "submerged pipeline under CP")
_B401_CP = AllowanceBasis("DNV-RP-B401", "rate", "b401.rate.submerged_cp",
                          "CP designed for the full life")
_NORSOK_THIN = AllowanceBasis("NORSOK M-001", "norsok splash", "norsok.splash.rate",
                              "structure, thin coating, X = 5 yr", "thin")
_NORSOK_THICK = AllowanceBasis("NORSOK M-001", "norsok splash", "norsok.splash.rate",
                               "structure, thick coating, X = 10 yr; minimum not held", "thick")
_J101_LOW = AllowanceBasis("DNV-OS-J101", "rate", "j101.rate.splash_low",
                           "North Sea, lower bound; wind support structures")
_J101_HIGH = AllowanceBasis("DNV-OS-J101", "rate", "j101.rate.splash_high",
                            "North Sea, upper bound; wind support structures")
_CHAIN_SPLASH = AllowanceBasis("NORSOK M-001", "rate", "norsok.chain.rate_splash", "mooring chain")
_CHAIN_SUB = AllowanceBasis("NORSOK M-001", "rate", "norsok.chain.rate_submerged", "mooring chain")
_F101_INT = AllowanceBasis("DNV-OS-F101", "minimum", "f101.ca.internal_cmn_min",
                           "minimum, liquid water; design value from a corrosion assessment")
_INTERNAL_OPERATOR = (
    AllowanceBasis("API RP 1111", "not prescribed", "api1111.ca.treatment",
                   "burst on wall less allowance; value operator-specified"),
    AllowanceBasis("ASME B31.4", "not prescribed", "b314.ca.treatment", "t_n = t + A; A operator-specified"),
    AllowanceBasis("ASME B31.8", "not prescribed", "b318.ca.treatment", "value operator-specified"),
)

# (zone, service) -> bases. A missing pair has no rule held: no pipeline in the
# splash zone; no free-corrosion rate for pipe or structures; no internal rule
# for structures or chain.
RULES: dict[tuple[str, str], tuple[AllowanceBasis, ...]] = {
    ("splash", "riser"): (_F101_RISER_SPLASH,),
    ("splash", "structure"): (_NORSOK_THIN, _NORSOK_THICK, _J101_LOW, _J101_HIGH),
    ("splash", "mooring_chain"): (_CHAIN_SPLASH,),
    ("submerged_cp", "pipeline"): (_F101_CP,),
    ("submerged_cp", "riser"): (_F101_CP,),
    ("submerged_cp", "structure"): (_B401_CP,),
    ("submerged_free", "mooring_chain"): (_CHAIN_SUB,),
    ("internal", "pipeline"): (_F101_INT, *_INTERNAL_OPERATOR),
    ("internal", "riser"): (_F101_INT, *_INTERNAL_OPERATOR),
}


@dataclass(frozen=True)
class AllowanceRow:
    zone: str
    service: str
    design_life_yr: float
    basis: AllowanceBasis
    rate_mm_per_yr: float | None
    allowance_mm: float | None  # None: not prescribed by the code
    governs: str  # rate / code minimum / code value / not prescribed / not held
    above_norsok_max: bool | None
    clause_status: str
    cite: str


def allowance_from_rate(rate_mm_per_yr: float, design_life_yr: float, coating_credit_yr: float = 0.0) -> float:
    """Allowance = rate x (design life - coating credit), in mm; credit capped at the life."""
    values = []
    for name, v in (("rate_mm_per_yr", rate_mm_per_yr), ("design_life_yr", design_life_yr),
                    ("coating_credit_yr", coating_credit_yr)):
        try:
            x = finite(name, v)  # refuses bool: a YAML flag in a rate field is a config error
        except TypeError as exc:
            raise ValueError(str(exc)) from exc
        if x < 0.0:
            raise ValueError(f"{name} must be finite and >= 0")
        values.append(x)
    rate, life, credit = values
    return rate * max(life - credit, 0.0)


def bases_for(zone: str, service: str) -> tuple[AllowanceBasis, ...]:
    if zone not in ZONES or service not in SERVICES:
        raise ValueError(f"zone must be one of {ZONES}, service one of {SERVICES}")
    return RULES.get((zone, service), ())


def norsok_splash_allowance(design_life_yr: float, coating: str) -> tuple[float | None, str]:
    """NORSOK M-001 4.3.4 splash-zone allowance for a structure (mm) and what governs.

    Thin coating: ``max(5, (life - 5) x 0.4)``; the rate term exceeds 5 mm
    above 17.5 years. Thick coating: ``(life - 10) x 0.4`` above 17.5 years;
    the thick-coating minimum is not held, so shorter lives return ``None``.
    """
    reg = load_register()
    if coating not in ("thin", "thick"):
        raise ValueError("coating must be 'thin' or 'thick'")
    rate = float(reg["norsok.splash.rate"].require())
    threshold = float(reg["norsok.splash.life_threshold"].require())
    credit = float(reg[f"norsok.splash.credit_{coating}_coating"].require())
    minimum = reg[f"norsok.splash.min_{coating}_coating"].value
    by_rate = allowance_from_rate(rate, design_life_yr, credit)
    if design_life_yr > threshold:
        if minimum is not None and float(minimum) > by_rate:
            return float(minimum), "code minimum"
        return by_rate, "rate"
    if minimum is None:
        return None, "not held"
    return float(minimum), "code minimum"


def evaluate(zone: str, service: str, basis: AllowanceBasis, design_life_yr: float,
             coating_credit_yr: float = 0.0) -> AllowanceRow:
    """One row. ``coating_credit_yr`` applies to ``rate`` rules only."""
    for name, v in (("design_life_yr", design_life_yr), ("coating_credit_yr", coating_credit_yr)):
        if not math.isfinite(v) or v < 0.0:
            raise ValueError(f"{name} must be finite and >= 0, got {v}")
    reg = load_register()
    entry = reg[basis.key]
    rate = allowance = None
    if basis.kind == "rate":
        rate = float(entry.require())
        allowance = allowance_from_rate(rate, design_life_yr, coating_credit_yr)
        governs = "rate"
    elif basis.kind == "minimum":
        allowance = float(entry.require())
        governs = "code minimum"
    elif basis.kind == "fixed":
        allowance = float(entry.require())
        governs = "code value"
    elif basis.kind == "norsok splash":
        rate = float(entry.require())
        allowance, governs = norsok_splash_allowance(design_life_yr, basis.coating)
    elif basis.kind == "not prescribed":
        governs = "not prescribed"
    else:  # pragma: no cover - guarded by RULES
        raise ValueError(f"unknown kind {basis.kind!r}")
    norsok_max = reg[NORSOK_MAX_KEY].value
    above = None
    if allowance is not None and norsok_max is not None and service in NORSOK_MAX_SERVICES:
        above = allowance > float(norsok_max)
    return AllowanceRow(zone, service, float(design_life_yr), basis, rate, allowance, governs,
                        above, entry.clause_status, entry.cite())


def allowance_table(zone: str, service: str, design_life_yr: float,
                    coating_credit_yr: float = 0.0) -> list[AllowanceRow]:
    return [evaluate(zone, service, b, design_life_yr, coating_credit_yr) for b in bases_for(zone, service)]


# ---------------------------------------------------------------- reference case
@dataclass(frozen=True)
class SpreadRow:
    row: AllowanceRow
    wall_after_mm: float | None  # nominal wall less the allowance
    nominal_wall_mm: float

    @property
    def wall_fraction(self) -> float | None:
        if self.wall_after_mm is None:
            return None
        return self.wall_after_mm / self.nominal_wall_mm


REFERENCE_SERVICES = ("riser", "structure", "mooring_chain")


def reference_spread(design_life_yr: float | None = None, wall_mm: float | None = None) -> list[SpreadRow]:
    """Reference-case rows at one design life.

    Splash and submerged rows for the riser, a structure and mooring chain,
    and the internal rows for the riser. ``wall_after_mm`` is the nominal wall
    less the allowance, reported for the pipe (riser) rows only.
    """
    life = REFERENCE_CASE["design_life_yr"] if design_life_yr is None else design_life_yr
    wall = REFERENCE_CASE["wall_mm"] if wall_mm is None else wall_mm
    if not math.isfinite(wall) or wall <= 0.0:
        raise ValueError(f"wall_mm must be finite and > 0, got {wall}")
    out = []
    for zone in ZONES:
        for service in REFERENCE_SERVICES:
            for row in allowance_table(zone, service, life):
                pipe = service in NORSOK_MAX_SERVICES
                after = None if row.allowance_mm is None or not pipe else wall - row.allowance_mm
                out.append(SpreadRow(row, after, wall))
    return out


def spread_summary(rows: list[SpreadRow]) -> dict[str, float | None]:
    """Splash-zone spread over the rows that give a number, and step ratios.

    A ratio is ``None`` when a term is not held (NORSOK thick coating at or
    below 17.5 years has no transcribed minimum) or its denominator is zero
    (every rate row is 0 mm at a zero design life).
    """
    splash = {(r.row.service, r.row.basis.key, r.row.basis.coating): r.row.allowance_mm
              for r in rows if r.row.zone == "splash" and r.row.allowance_mm is not None}
    values = list(splash.values())
    if not values:
        raise ValueError("no splash-zone row gives an allowance")

    def ratio(num: float | None, den: float | None) -> float | None:
        return None if num is None or den is None or den == 0.0 else num / den

    thin = splash.get(("structure", "norsok.splash.rate", "thin"))
    thick = splash.get(("structure", "norsok.splash.rate", "thick"))
    j_low = splash.get(("structure", "j101.rate.splash_low", ""))
    j_high = splash.get(("structure", "j101.rate.splash_high", ""))
    return {
        "splash_min_mm": min(values),
        "splash_max_mm": max(values),
        "splash_ratio": ratio(max(values), min(values)),
        "norsok_thin_over_thick": ratio(thin, thick),
        "j101_high_over_low": ratio(j_high, j_low),
    }


def spread_table_markdown(rows: list[SpreadRow]) -> str:
    def mm(v: float | None) -> str:
        return "-" if v is None else f"{v:.3f}"

    lines = [
        "| Zone | Service | Code | Rule | Rate (mm/yr) | Allowance (mm) | Wall after allowance (mm) | Above NORSOK max | Clause status |",
        "|---|---|---|---|---|---|---|---|---|",
    ]
    for s in rows:
        r = s.row
        rate = "-" if r.rate_mm_per_yr is None else f"{r.rate_mm_per_yr:.2f}"
        above = "-" if r.above_norsok_max is None else ("yes" if r.above_norsok_max else "no")
        after = "-" if s.wall_after_mm is None else f"{s.wall_after_mm:.3f}"
        code = f"{r.basis.code} ({r.basis.coating} coating)" if r.basis.coating else r.basis.code
        lines.append(f"| {r.zone} | {r.service} | {code} | {r.governs} | {rate} | {mm(r.allowance_mm)} | "
                     f"{after} | {above} | {r.clause_status} |")
    return "\n".join(lines)


# ---------------------------------------------------------------- ASME B31.4 wall
def b314_pressure_wall(p_internal_mpa: float, outer_diameter_mm: float, smys_mpa: float,
                       weld_joint_factor: float = 1.0) -> float:
    """ASME B31.4 pressure-design wall t = P_i D / (2 S), S = F E SMYS (mm)."""
    for name, v in (("p_internal_mpa", p_internal_mpa), ("outer_diameter_mm", outer_diameter_mm),
                    ("smys_mpa", smys_mpa), ("weld_joint_factor", weld_joint_factor)):
        if not math.isfinite(v) or v <= 0.0:
            raise ValueError(f"{name} must be finite and > 0")
    f = float(load_register()["b314.design_factor"].require())
    return p_internal_mpa * outer_diameter_mm / (2.0 * f * weld_joint_factor * smys_mpa)


def b314_nominal_wall(pressure_wall_mm: float, allowance_mm: float) -> float:
    """ASME B31.4 t_n = t + A (mm); A here is the corrosion allowance only."""
    if not (math.isfinite(pressure_wall_mm) and math.isfinite(allowance_mm)):
        raise ValueError("pressure_wall_mm and allowance_mm must be finite")
    if pressure_wall_mm <= 0.0 or allowance_mm < 0.0:
        raise ValueError("pressure_wall_mm must be > 0 and allowance_mm >= 0")
    return pressure_wall_mm + allowance_mm
