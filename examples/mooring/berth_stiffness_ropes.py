"""Berth stiffness and natural periods of a generic bulk carrier for four line choices.

Prints Table 1 of docs/domains/mooring/berth-stiffness.md. Every number below is a made-up, generic input.
"""

from __future__ import annotations

from dataclasses import dataclass

from digitalmodel.subsea.mooring_analysis.berth_pretension import BerthLine, balance_pretension
from digitalmodel.subsea.mooring_analysis.berth_stiffness import (
    Fender,
    ShipMass,
    StiffLine,
    berth_stiffness,
    line_stiffness,
    natural_periods,
    nearest_rope_by_mbl,
    smallest_rope_with_mbl,
)
from digitalmodel.subsea.mooring_analysis.line_strength import ship_design_mbl

KN_PER_TONNE = 9.80665
SIDE_AREA_M2 = 2900.0  # side area above water at ballast draft, generic Supramax-size ship
TAIL_LENGTH_M = 11.0
TAIL_MBL_FACTOR = 1.25  # tail breaking load over line breaking load, low end of OCIMF MEG4 (2018) figure 1.3
PRETENSION_RANGE_PERCENT = (5.0, 8.0)  # 5 to 10 % assumed for PIANC MarCom WG 153B (2022), p. 7-166
PRETENSION_TARGET_PERCENT = 7.0

# Metres: x forward, y toward the berth, z up. Ship centre at x = 0, y = 0; hull side at y = 16. Pairs of lines.
GEOMETRY = [
    ("Head", (92, 12, 10), (140, 38, 3)),
    ("Forward breast", (80, 14, 10), (68, 50, 3)),
    ("Forward spring", (60, 14, 10), (25, 50, 3)),
    ("Aft spring", (-60, 14, 10), (-25, 50, 3)),
    ("Aft breast", (-80, 14, 10), (-68, 50, 3)),
    ("Stern", (-92, 12, 10), (-140, 38, 3)),
]
FENDERS = [(-30.0, 2000.0), (30.0, 2000.0)]  # x in m, stiffness in kN/m
FENDER_CENTRE = (0.0, 16.0)

# Illustrative inputs. Replace them with the ship's own values and a draft-and-depth-specific added mass.
DISPLACEMENT_T = 70000.0
ADDED_SURGE_FRACTION = 0.1
ADDED_SWAY_FRACTION = 0.8
GYRADIUS_M = 47.5  # 0.25 x 190 m
ADDED_YAW_FRACTION = 0.5


@dataclass(frozen=True)
class Option:
    name: str
    rope_label: str
    tail_label: str
    mbl_t: float
    surge: float
    sway: float
    yaw: float
    period_surge: float
    period_sway: float
    period_yaw: float
    sway_with_fenders: float
    period_sway_with_fenders: float
    period_yaw_with_fenders: float
    ea_estimate: bool


def _options():
    pp65 = nearest_rope_by_mbl(65 * KN_PER_TONNE, material="pp_pet")
    pp80 = nearest_rope_by_mbl(80 * KN_PER_TONNE, material="pp_pet")
    hm80 = nearest_rope_by_mbl(80 * KN_PER_TONNE, material="hmpe", series="hyper_xii")
    tail = smallest_rope_with_mbl(TAIL_MBL_FACTOR * hm80.mbl_kn, material="pp_pet")
    return [
        ("PP/PET 65 t", pp65, None),
        ("PP/PET 80 t", pp80, None),
        ("HMPE 80 t with tail", hm80, tail),
        ("HMPE 80 t, no tail", hm80, None),
    ]


def compute():
    pull_lines = [BerthLine(n, f, b, 1000.0, 2) for n, f, b in GEOMETRY]
    balance = balance_pretension(
        pull_lines,
        minimum_percent=PRETENSION_RANGE_PERCENT[0],
        maximum_percent=PRETENSION_RANGE_PERCENT[1],
        target_percent=PRETENSION_TARGET_PERCENT,
        fender_centre=FENDER_CENTRE,
    )
    pull = balance.load.toward_berth_kn
    compression = pull / sum(k for _, k in FENDERS)
    fenders = [Fender(x, k, compression) for x, k in FENDERS]
    mass = ShipMass(
        DISPLACEMENT_T,
        ADDED_SURGE_FRACTION * DISPLACEMENT_T,
        ADDED_SWAY_FRACTION * DISPLACEMENT_T,
        DISPLACEMENT_T * GYRADIUS_M**2,
        ADDED_YAW_FRACTION * DISPLACEMENT_T * GYRADIUS_M**2,
    )
    rows = []
    for name, rope, tail in _options():
        lines = []
        estimate = rope.ea_is_estimate or bool(tail and tail.ea_is_estimate)
        for n, f, b in GEOMETRY:
            length = StiffLine(n, f, b, 1.0, 0.0).length_m
            tension = balance.percent_mbl[n] / 100.0 * rope.mbl_kn
            ls = line_stiffness(
                rope,
                length - (TAIL_LENGTH_M if tail else 0.0),
                tail,
                TAIL_LENGTH_M if tail else 0.0,
                pretension_kn=tension,
            )
            lines.append(StiffLine(n, f, b, ls.k_kn_per_m, tension, count=2))
        stiff = berth_stiffness(lines)
        per = natural_periods(stiff, mass)
        with_f = berth_stiffness(lines, fenders, ship_side_y_m=FENDER_CENTRE[1])
        per_f = natural_periods(with_f, mass)
        rows.append(
            Option(
                name,
                rope.label,
                tail.label if tail else "none",
                rope.mbl_kn / KN_PER_TONNE,
                stiff.surge,
                stiff.sway,
                stiff.yaw,
                per.surge_s,
                per.sway_s,
                per.yaw_s,
                with_f.sway,
                per_f.sway_s,
                per_f.yaw_s,
                estimate,
            )
        )
    return balance, pull, rows


def main() -> None:
    mbl = ship_design_mbl(SIDE_AREA_M2)
    balance, pull, rows = compute()
    print(f"ship design MBL {mbl:.0f} kN = {mbl / KN_PER_TONNE:.1f} t; pull toward berth {pull:.0f} kN")
    print("Lines only")
    print("| Option | Rope | Tail | MBL (t) | Surge (kN/m) | Sway (kN/m) | Yaw (MN m/rad) | T surge (s) | T sway (s) | T yaw (s) |")
    for r in rows:
        print(
            f"| {r.name} | {r.rope_label} | {r.tail_label} | {r.mbl_t:.1f} | {r.surge:.0f} | {r.sway:.0f} "
            f"| {r.yaw / 1000:.1f} | {r.period_surge:.1f} | {r.period_sway:.1f} | {r.period_yaw:.1f} |"
        )
    print("Fenders in contact")
    print("| Option | Sway (kN/m) | T sway (s) | T yaw (s) | EA estimate |")
    for r in rows:
        print(
            f"| {r.name} | {r.sway_with_fenders:.0f} | {r.period_sway_with_fenders:.1f} "
            f"| {r.period_yaw_with_fenders:.1f} | {r.ea_estimate} |"
        )


if __name__ == "__main__":
    main()
