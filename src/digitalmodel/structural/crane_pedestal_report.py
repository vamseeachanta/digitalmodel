"""Crane pedestal combined report and synthetic sample (W2 step 4, #6733).

Runs the shell section check (:mod:`.crane_pedestal`, step 1), the flange bolt
group check (:mod:`.crane_pedestal_bolts`, step 2) and the deck insert plate
check (:mod:`.crane_pedestal_deck`, step 3) on one load set and writes one
Markdown report under one verdict. The synthetic sample is kept at
docs/domains/structural/w2-crane-pedestal-sample-report.md (no client data).

Inputs are SI: N, N m, m and Pa (the report shows MPa and kN). The axial force
is signed, uplift positive (the bolt check uses the sign; the shell and deck
checks use its magnitude). Allowables and bolt capacities are inputs from the
governing rule; this module states no rule value.

Accepted domain: as the three checks (each input is validated there with
``digitalmodel.common.validate``); ``title`` is a ``str``.
"""

from __future__ import annotations

from digitalmodel.common.limits import display_round, within_limit

from .crane_pedestal import pedestal_shell_check
from .crane_pedestal_bolts import bolt_group_check
from .crane_pedestal_deck import deck_insert_check

__all__ = ["SAMPLE_INPUTS", "SAMPLE_TITLE", "pedestal_report", "sample_report"]

NOTICE = "Screening result. Verify with a qualified engineer before use."
SAMPLE_TITLE = "W2 sample: synthetic crane pedestal, shell, flange bolts and deck insert"
SAMPLE_INPUTS = {
    "outer_diameter": 2.0, "wall_thickness": 0.03, "bolt_circle_diameter": 2.2,
    "bolt_count": 24, "insert_thickness": 0.04, "axial_force": -2.0e6,
    "bending_moment": 8.0e6, "shear_force": 5.0e5, "torque": 1.0e6,
    "allowable_stress": 1.8e8, "bolt_tension_capacity": 8.0e5,
    "bolt_shear_capacity": 4.0e5, "allowable_shear": 1.2e8,
}


def pedestal_report(
    *, outer_diameter, wall_thickness, bolt_circle_diameter, bolt_count,
    insert_thickness, axial_force, bending_moment, shear_force, torque,
    allowable_stress, bolt_tension_capacity, bolt_shear_capacity, allowable_shear,
    title: str,
) -> str:
    """Markdown report: overall verdict and governing check first, then one table."""
    if not isinstance(title, str):
        raise TypeError(f"title must be a str, got {type(title).__name__}")
    loads = dict(axial_force=axial_force, bending_moment=bending_moment,
                 shear_force=shear_force, torque=torque)
    shell = pedestal_shell_check(outer_diameter, wall_thickness, **loads,
                                 allowable_stress=allowable_stress)
    bolts = bolt_group_check(bolt_circle_diameter, bolt_count, **loads,
                             tension_capacity=bolt_tension_capacity,
                             shear_capacity=bolt_shear_capacity)
    deck = deck_insert_check(outer_diameter, insert_thickness, **loads,
                             allowable_shear=allowable_shear)
    # (check, step, working, allowable, unit, utilisation); stresses in MPa, forces in kN
    rows = [
        ("shell von Mises", 1, shell.von_mises_stress / 1e6, float(allowable_stress) / 1e6,
         "MPa", shell.utilisation),
        ("bolt tension", 2, bolts.bolt_tension / 1e3, float(bolt_tension_capacity) / 1e3,
         "kN", bolts.tension_utilisation),
        ("bolt shear", 2, bolts.bolt_shear / 1e3, float(bolt_shear_capacity) / 1e3,
         "kN", bolts.shear_utilisation),
        ("bolt interaction", 2, bolts.interaction, 1.0, "-", bolts.interaction),
        ("deck insert shear", 3, deck.shear_stress / 1e6, float(allowable_shear) / 1e6,
         "MPa", deck.utilisation),
    ]
    passes = all(within_limit(r[5], 1.0) for r in rows)
    gov = max(rows, key=lambda r: r[5])
    lines = [
        f"# {title}",
        "",
        f"**{'PASS' if passes else 'FAIL'}**: governing check {gov[0]}, utilisation "
        f"{display_round(gov[5], 3, 1.0)} against 1.0.",
        "",
        "| Check | Step | Working | Allowable | Unit | Utilisation | Result |",
        "|---|---|---|---|---|---|---|",
    ]
    for name, step, work, allow, unit, uc in rows:
        d = 3 if unit == "-" else 1
        lines.append(
            f"| {name} | {step} | {work:.{d}f} | {allow:.{d}f} | {unit} | "
            f"{display_round(uc, 3, 1.0)} | {'PASS' if within_limit(uc, 1.0) else 'FAIL'} |"
        )
    lines += [
        "",
        "Table 1. Pedestal checks; utilisation is working / allowable, passing at 1.0 "
        "or less. Steps: 1 shell section, 2 flange bolt group (interaction "
        "(Ft/Ft,cap)^2 + (Fv/Fv,cap)^2), 3 deck insert plate at the perimeter cut.",
        "",
        "Allowables and bolt capacities are inputs; the ABS rule clause for each is "
        "not established in this report.",
        "",
        NOTICE,
        "",
    ]
    return "\n".join(lines)


def sample_report() -> str:
    """The synthetic W2 sample report (inputs in :data:`SAMPLE_INPUTS`)."""
    return pedestal_report(**SAMPLE_INPUTS, title=SAMPLE_TITLE)
