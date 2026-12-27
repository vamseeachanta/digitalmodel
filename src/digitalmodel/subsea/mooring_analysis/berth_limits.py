"""Check berth mooring lines against line, brake and vertical angle limits.

For each line the table gives the tension, the utilisation of the line and of the winch brake, the vertical
angle, and the check that governs. Utilisation is demand over limit: 1.0 is exactly at the limit, and a line
passes when each utilisation is at or below 1.0 and the brake-to-line ratio is strictly below 1.0.

* Line: tension / (fraction x applicable MBL). MEG4 uses the lesser of ship design MBL and the fitted line's
  MBL, UFC uses line strength.
* Brake: tension / brake holding load, where the holding load is a fraction of the ship design MBL. The
  brake should render before the line parts, so its holding load must also be below the line MBL:
  ``brake_to_line_ratio`` is reported and must be below 1.0.
* Vertical angle: |angle| / guideline angle. ``horizontal_share`` = cos(angle) is the part of the line's
  capacity that works along the plan.

Every limit is an input with its source and has no default. A limit that is not given, or an input it
needs, gives ``None`` and the status ``not evaluated``: nothing is assumed.

``MEG4_EXAMPLE_LIMITS`` lists values that OCIMF MEG4 (2018) states, with locators, for a caller who has
checked them against the book. They are paraphrased and not applied automatically. The clause for the
line limit by material needs confirming from the book.
"""

from __future__ import annotations

import math
from dataclasses import dataclass
from typing import Mapping, Sequence

from digitalmodel.common.validate import positive

from .berth_pretension import BerthLine

_TOL = 1e-9


@dataclass(frozen=True)
class Limit:
    """A limit value and where it comes from."""

    value: float
    source: str
    uses_ship_design_mbl: bool = False

    def __post_init__(self) -> None:
        if isinstance(self.value, bool) or not math.isfinite(self.value) or self.value <= 0:
            raise ValueError("a limit must be a finite positive number")
        if not self.source or not self.source.strip():
            raise ValueError("a limit needs its source")


#: Paraphrased MEG4 values, see docs/domains/mooring/berth-pretension.md tables 3 and 4. Check the book first.
MEG4_EXAMPLE_LIMITS = {
    "line_fraction_synthetic": Limit(0.50, "OCIMF MEG4 (2018), pp. 97 and 153, working limit of a synthetic line", uses_ship_design_mbl=True),
    "line_fraction_wire": Limit(0.55, "OCIMF MEG4 (2018), p. 97, working limit of a steel wire line", uses_ship_design_mbl=True),
    "brake_fraction_of_ship_mbl": Limit(0.60, "OCIMF MEG4 (2018), 6.3.4.1, p. 157, winch brake holding load"),
    "vertical_angle_deg": Limit(25.0, "OCIMF MEG4 (2018), 3.4.2, vertical angle guideline"),
}


#: UFC 4-159-03, Moorings, Digital UFC version 12/04/2026 (published 4 December 2026 on digital.wbdg.org; it
#: supersedes the PDF of 12 March 2020). 3-2.8, Table 3-4 gives minimum quasi-static factors of safety on new break
#: strength; the values are those of the 2020 edition, Table 3-7, p. 23. The digital edition has no page numbers.
#: The 2020 Table 3-7 gives the factor of 3 and the 15 % wet-nylon cut; the 2026 Table 3-4 locator is assumed.
_UFC_2026 = "UFC 4-159-03 (Digital UFC, version 12/04/2026)"
UFC_4_159_03_LIMITS = {
    "line_fraction_synthetic": Limit(1 / 3.0, f"{_UFC_2026}, 3-2.8, Table 3-4: factor of safety 3.0 on new synthetic line (assumed: locator not confirmed against the published text)"),
    "line_fraction_wire": Limit(1 / 3.0, f"{_UFC_2026}, 3-2.8, Table 3-4: factor of safety 3.0 on new wire rope (assumed: locator not confirmed against the published text)"),
    "wet_nylon_strength_factor": Limit(
        0.85, f"{_UFC_2026}, Table 3-4, note b: effective strength of wet nylon less 15 % (assumed: locator not confirmed against the published text)"
    ),
}

#: PIANC MarCom WG 153B (2022). Paraphrased, see docs/domains/mooring/berth-pretension.md table 3. It gives the winch
#: brake setting; a working limit of the line itself is not established from the clauses held in this repository.
PIANC_WG153B_LIMITS = {
    "brake_fraction_of_ship_mbl": Limit(0.60, "PIANC MarCom WG 153B (2022), 7.5, p. 7-171, winch brake setting (assumed: clause not confirmed from the book)"),
}


def line_working_limit_kn(
    mbl_kn: float, fraction: Limit, strength_factor: Limit | None = None, *,
    ship_design_mbl_kn: float | None = None,
) -> float:
    """Highest steady tension a code allows in one line: fraction x MBL, times a strength reduction if given.

    Input domain: ``mbl_kn`` and, when given, ``ship_design_mbl_kn`` are finite positive real scalars in kN
    (``digitalmodel.common.validate.positive``); booleans, NaN, None, complex, timedelta and text are refused.

    A fraction on ship design MBL (MEG4) uses the lesser of the ship design MBL and the fitted line's MBL. OCIMF
    MEG4 (2018) is cited for a line design break force of 100 to 105 % of ship design MBL (assumed: the clause is
    not confirmed from the book), so a compliant line leaves the limit at fraction x ship design MBL; a weaker
    fitted line cannot carry more than fraction x its own MBL.
    """
    mbl_kn = positive("the line MBL (mbl_kn)", mbl_kn)
    if fraction.value > 1 or (strength_factor and strength_factor.value > 1):
        raise ValueError("working fraction and reduction factor must be in (0, 1]")
    # OCIMF STS Mooring Load Guide (2022), p. 5.
    if fraction.uses_ship_design_mbl:
        if ship_design_mbl_kn is None:
            raise ValueError("positive ship_design_mbl_kn required for the working limit")
        ship = positive("ship_design_mbl_kn", ship_design_mbl_kn)
        mbl_kn = min(ship, mbl_kn)
    return fraction.value * mbl_kn * (strength_factor.value if strength_factor else 1.0)


@dataclass(frozen=True)
class Limits:
    """The limits of one berth plan. Leave out any that the project has not set."""

    line_fraction_of_mbl: Limit | None = None
    brake_fraction_of_ship_mbl: Limit | None = None
    ship_design_mbl_kn: Limit | None = None
    vertical_angle_deg: Limit | None = None

    def __post_init__(self) -> None:
        for fraction in (self.line_fraction_of_mbl, self.brake_fraction_of_ship_mbl):
            if fraction and fraction.value > 1:
                raise ValueError("line and brake fractions must be in (0, 1]")


@dataclass(frozen=True)
class LineCheck:
    name: str
    tension_kn: float
    vertical_angle_deg: float
    horizontal_share: float
    line_utilisation: float | None
    brake_utilisation: float | None
    brake_to_line_ratio: float | None
    angle_utilisation: float | None
    governing: str
    passes: bool | None

    @property
    def status(self) -> str:
        return "not evaluated" if self.passes is None else ("pass" if self.passes else "FAIL")


def check_lines(
    lines: Sequence[BerthLine], tension_kn: Mapping[str, float], limits: Limits
) -> list[LineCheck]:
    """Utilisation of every line against every limit that is given."""
    out = []
    for ln in lines:
        if ln.name not in tension_kn:
            raise ValueError(f"{ln.name}: no tension given")
        t = float(tension_kn[ln.name])
        if not math.isfinite(t) or t < 0:
            raise ValueError(f"{ln.name}: tension must be finite and not negative")
        angle = ln.vertical_angle_deg
        line_u = brake_u = ratio = angle_u = None
        if limits.line_fraction_of_mbl:
            ship = limits.ship_design_mbl_kn
            line_u = t / line_working_limit_kn(
                ln.mbl_kn, limits.line_fraction_of_mbl, ship_design_mbl_kn=ship.value if ship else None
            )
        if limits.brake_fraction_of_ship_mbl and limits.ship_design_mbl_kn:
            hold = limits.brake_fraction_of_ship_mbl.value * limits.ship_design_mbl_kn.value
            brake_u = t / hold
            ratio = hold / ln.mbl_kn
        if limits.vertical_angle_deg:
            angle_u = abs(angle) / limits.vertical_angle_deg.value
        scored = {
            "line": line_u,
            "brake": brake_u,
            "brake renders before line parts": None if ratio is None else ratio,
            "vertical angle": angle_u,
        }
        scored = {k: v for k, v in scored.items() if v is not None}
        if scored:
            governing = max(scored, key=scored.get)
            passes = all(v <= 1 + _TOL for v in scored.values()) and (ratio is None or ratio < 1)
        else:
            governing, passes = "none: no limit given", None
        out.append(
            LineCheck(
                ln.name, t, angle, math.cos(math.radians(angle)), line_u, brake_u, ratio, angle_u, governing, passes
            )
        )
    return out


def _fmt(v: float | None, spec: str) -> str:
    return "not evaluated" if v is None else format(v, spec)


def table(checks: Sequence[LineCheck]) -> str:
    """One Markdown table, one row per line."""
    rows = [
        "| Line | Tension (kN) | Line util. | Brake util. | Brake/line MBL | Vertical angle (deg) | Angle util. | Horizontal share | Governing | Status |",
        "|---|---:|---:|---:|---:|---:|---:|---:|---|---|",
    ]
    for c in checks:
        rows.append(
            f"| {c.name} | {c.tension_kn:.1f} | {_fmt(c.line_utilisation, '.3f')} | {_fmt(c.brake_utilisation, '.3f')} "
            f"| {_fmt(c.brake_to_line_ratio, '.3f')} | {c.vertical_angle_deg:.2f} | {_fmt(c.angle_utilisation, '.3f')} "
            f"| {c.horizontal_share:.3f} | {c.governing} | {c.status} |"
        )
    return "\n".join(rows)
