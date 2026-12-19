"""Corrosion-allowance rules across codes, and the reference-case spread.

Carbon / C-Mn steel. Three kinds of rule appear across the codes:

* ``rate``           allowance = rate x (design life - coating credit);
* ``minimum``        a fixed minimum allowance (DNV-ST-F101 internal C-Mn);
* ``not prescribed`` the code adds no number; the operator sets it
                     (API RP 1111, ASME B31.4, ASME B31.8).

NORSOK M-001's carbon-steel maximum is applied to every result as a check
(``above_norsok_max``), not as a rule that sets the allowance.

Values come from ``data/corrosion_basis_register.yml``; all clause references
there are ``to verify``.

Reference case (issue #5003): 12 in pipe (OD 323.9 mm), 12.7 mm wall,
25-year design life, splash zone and submerged.
"""

from __future__ import annotations

import math
from dataclasses import dataclass

from digitalmodel.corrosion_allowance.sources import load_register

ZONES = ("splash", "submerged_cp", "submerged_free", "internal")
SERVICES = ("pipeline", "riser", "structure")
REFERENCE_CASE = {"outer_diameter_mm": 323.9, "wall_mm": 12.7, "design_life_yr": 25.0}
NORSOK_MAX_KEY = "norsok.ca.cs_max"


@dataclass(frozen=True)
class AllowanceBasis:
    code: str
    kind: str  # rate / minimum / not prescribed
    key: str  # register key holding the rate, minimum or treatment
    note: str = ""


_F101_SPLASH = AllowanceBasis("DNV-ST-F101", "rate", "f101.rate.riser_splash",
                              "riser splash zone, ambient temperature")
_B401_SPLASH = AllowanceBasis("DNV-RP-B401", "rate", "b401.rate.splash",
                              "bare steel splash zone; document attribution to verify")
_B401_CP = AllowanceBasis("DNV-RP-B401", "rate", "b401.rate.submerged_cp",
                          "CP designed for the full life")
_B401_FREE = AllowanceBasis("DNV-RP-B401", "rate", "b401.rate.submerged_free",
                            "no CP (lapsed or not provided)")
_F101_INT = AllowanceBasis("DNV-ST-F101", "minimum", "f101.ca.internal_cmn_min",
                           "minimum; design value from a corrosion assessment")
_INTERNAL_OPERATOR = (
    AllowanceBasis("API RP 1111", "not prescribed", "api1111.ca.treatment", "operator-specified"),
    AllowanceBasis("ASME B31.4", "not prescribed", "b314.ca.treatment", "t_n = t + A; A operator-specified"),
    AllowanceBasis("ASME B31.8", "not prescribed", "b318.ca.treatment", "no allowance term in the design formula"),
)

# (zone, service) -> bases. A missing pair is not applicable (no pipeline in the
# splash zone; internal allowance on a structure is not covered).
RULES: dict[tuple[str, str], tuple[AllowanceBasis, ...]] = {
    ("splash", "riser"): (_F101_SPLASH, _B401_SPLASH),
    ("splash", "structure"): (_B401_SPLASH,),
    ("submerged_cp", "pipeline"): (_B401_CP,),
    ("submerged_cp", "riser"): (_B401_CP,),
    ("submerged_cp", "structure"): (_B401_CP,),
    ("submerged_free", "pipeline"): (_B401_FREE,),
    ("submerged_free", "riser"): (_B401_FREE,),
    ("submerged_free", "structure"): (_B401_FREE,),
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
    governs: str  # rate / code minimum / not prescribed
    above_norsok_max: bool | None
    clause_status: str
    cite: str


def allowance_from_rate(rate_mm_per_yr: float, design_life_yr: float, coating_credit_yr: float = 0.0) -> float:
    """Allowance = rate x (design life - coating credit), in mm; credit capped at the life."""
    for name, v in (("rate_mm_per_yr", rate_mm_per_yr), ("design_life_yr", design_life_yr),
                    ("coating_credit_yr", coating_credit_yr)):
        if not math.isfinite(v) or v < 0.0:
            raise ValueError(f"{name} must be finite and >= 0")
    return rate_mm_per_yr * max(design_life_yr - coating_credit_yr, 0.0)


def bases_for(zone: str, service: str) -> tuple[AllowanceBasis, ...]:
    if zone not in ZONES or service not in SERVICES:
        raise ValueError(f"zone must be one of {ZONES}, service one of {SERVICES}")
    return RULES.get((zone, service), ())


def evaluate(zone: str, service: str, basis: AllowanceBasis, design_life_yr: float,
             coating_credit_yr: float = 0.0) -> AllowanceRow:
    reg = load_register()
    entry = reg[basis.key]
    norsok_max = reg[NORSOK_MAX_KEY].value
    rate = allowance = None
    if basis.kind == "rate":
        rate = float(entry.require())
        allowance = allowance_from_rate(rate, design_life_yr, coating_credit_yr)
        governs = "rate"
    elif basis.kind == "minimum":
        allowance = float(entry.require())
        governs = "code minimum"
    elif basis.kind == "not prescribed":
        governs = "not prescribed"
    else:  # pragma: no cover - guarded by RULES
        raise ValueError(f"unknown kind {basis.kind!r}")
    above = None if allowance is None or norsok_max is None else allowance > float(norsok_max)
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


def reference_spread(design_life_yr: float | None = None, wall_mm: float | None = None) -> list[SpreadRow]:
    """Reference-case rows: riser in the splash zone and submerged, plus internal."""
    life = REFERENCE_CASE["design_life_yr"] if design_life_yr is None else design_life_yr
    wall = REFERENCE_CASE["wall_mm"] if wall_mm is None else wall_mm
    out = []
    for zone in ZONES:
        for row in allowance_table(zone, "riser", life):
            after = None if row.allowance_mm is None else wall - row.allowance_mm
            out.append(SpreadRow(row, after, wall))
    return out


def spread_summary(rows: list[SpreadRow]) -> dict[str, float]:
    """External spread over the rate rules with a non-zero allowance, and zone ratio."""
    ext = {(r.row.zone, r.row.basis.key): r.row.allowance_mm for r in rows if r.row.governs == "rate"}
    splash = [v for (z, _), v in ext.items() if z == "splash"]
    free = ext[("submerged_free", "b401.rate.submerged_free")]
    return {
        "splash_min_mm": min(splash),
        "splash_max_mm": max(splash),
        "splash_code_ratio": max(splash) / min(splash),
        "splash_over_submerged_free": min(splash) / free,
        "submerged_cp_mm": ext[("submerged_cp", "b401.rate.submerged_cp")],
    }


def spread_table_markdown(rows: list[SpreadRow]) -> str:
    def mm(v: float | None) -> str:
        return "not prescribed" if v is None else f"{v:.3f}"

    lines = [
        "| Zone | Code | Rule | Rate (mm/yr) | Allowance (mm) | Wall after allowance (mm) | Above NORSOK max | Clause status |",
        "|---|---|---|---|---|---|---|---|",
    ]
    for s in rows:
        r = s.row
        rate = "-" if r.rate_mm_per_yr is None else f"{r.rate_mm_per_yr:.2f}"
        above = "-" if r.above_norsok_max is None else ("yes" if r.above_norsok_max else "no")
        after = "-" if s.wall_after_mm is None else f"{s.wall_after_mm:.3f}"
        lines.append(f"| {r.zone} | {r.basis.code} | {r.governs} | {rate} | {mm(r.allowance_mm)} | "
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
    if pressure_wall_mm <= 0.0 or allowance_mm < 0.0:
        raise ValueError("pressure_wall_mm must be > 0 and allowance_mm >= 0")
    return pressure_wall_mm + allowance_mm
