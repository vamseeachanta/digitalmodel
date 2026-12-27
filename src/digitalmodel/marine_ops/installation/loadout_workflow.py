"""Workflow W4 step 4: loadout stages, ballast and barge strength in one report.

Chains ``loadout_stages`` (cargo share at each skid position), ``loadout_ballast``
(two-group ballast that keeps the barge level), ``loadout_girder`` (still-water
bending per stage) and the barge hull girder check of #4668
(``check_barge_strength``, ABS Steel Barges 2024, 3-2-1) without repeating
them, and builds the synthetic sample report kept at
docs/domains/marine_ops/w4-loadout-sample-report.md (no client data).
"""

from __future__ import annotations

from collections.abc import Sequence

from digitalmodel.common.limits import display_round, within_limit
from digitalmodel.common.validate import non_negative, positive
from digitalmodel.naval_architecture.barge_longitudinal_strength import (
    BargeDimensions,
    check_barge_strength,
)
from digitalmodel.naval_architecture.hull_girder_screening import SectionElement

from .loadout_ballast import loadout_ballast
from .loadout_girder import loadout_girder
from .loadout_stages import loadout_stages

__all__ = ["NOTICE", "loadout_report", "sample_report"]

NOTICE = "Screening result. Verify with a qualified engineer before use."
SAMPLE_TITLE = "W4 sample: synthetic box barge loadout, ballast and strength"
# 100 m box barge, 30 m x 6 m, two 30 m ballast groups; 1500 t cargo 20 m long
# skids on over the stern (quay edge at x = 0) until centred at midship. Deck
# and bottom are lumped with their longitudinals (0.72 m2 each); 12 mm sides.
SAMPLE_BARGE = BargeDimensions(96.0, 30.0, 6.0, 0.95)
SAMPLE_SECTION = (
    SectionElement("deck and longitudinals", 6.0, 0.72),
    SectionElement("bottom and longitudinals", 0.0, 0.72),
    SectionElement("side shells", 3.0, 2 * 6.0 * 0.012, 2 * 0.012 * 6.0**3 / 12),
)
SAMPLE_INPUTS = {
    "cargo_mass_t": 1500.0, "cargo_length_m": 20.0,
    "front_m": [5.0, 10.0, 20.0, 40.0, 60.0], "hull_length_m": 100.0,
    "lightship_t": 2000.0, "tank_lcg_m": [15.0, 85.0], "tank_length_m": [30.0, 30.0],
    "initial_ballast_t": [3000.0, 3000.0], "capacity_t": [4000.0, 4000.0],
}


def loadout_report(
    barge: BargeDimensions,
    section: Sequence[SectionElement],
    *,
    cargo_mass_t: object,
    cargo_length_m: object,
    front_m: object,
    hull_length_m: object,
    lightship_t: object,
    tank_lcg_m: object,
    tank_length_m: object,
    initial_ballast_t: object,
    capacity_t: object,
    title: str,
) -> str:
    """Markdown report: overall verdict, ballast by stage, then hull girder.

    Domain: each numeric input as accepted by the step it feeds (quay edge at
    x = 0, the aft end); ``barge`` a BargeDimensions whose four fields are
    finite positive reals; ``section`` a non-empty sequence of SectionElement
    rows, each with ``z_m`` and ``i_self_m4`` finite and at least zero and
    ``area_m2`` finite and positive (``check_barge_strength`` further bounds
    ``z_m`` by the depth); ``title`` one non-empty line of text. Booleans,
    NumPy booleans, NaN, None, time values, complex values and text are
    refused for every numeric field (digitalmodel.common.validate).

    The verdict covers ballast capacity and ABS 3-2-1/3.1 and /5 only. Section
    2 always states 3-2-1/7 still-water shear stress, and 3-2-1/1 when breadth
    / depth is above 4, as not established. If a stage needs negative ballast
    the girder checks are not run and the verdict says so.
    """
    if not isinstance(barge, BargeDimensions):
        raise TypeError(f"barge must be a BargeDimensions, got {type(barge).__name__}")
    dims = {field: positive(f"barge.{field}", getattr(barge, field))
            for field in ("rule_length_m", "breadth_m", "depth_m", "block_coefficient")}
    if isinstance(section, (str, bytes)) or not isinstance(section, Sequence):
        raise TypeError(f"section must be a sequence of SectionElement, got {type(section).__name__}")
    if not section:
        raise ValueError("section must hold at least one SectionElement")
    for i, row in enumerate(section):
        if not isinstance(row, SectionElement):
            raise TypeError(f"section[{i}] must be a SectionElement, got {type(row).__name__}")
        non_negative(f"section[{i}].z_m", row.z_m)
        positive(f"section[{i}].area_m2", row.area_m2)
        non_negative(f"section[{i}].i_self_m4", row.i_self_m4)
    if not isinstance(title, str):
        raise TypeError(f"title must be text, got {type(title).__name__}")
    if not title.strip() or "\n" in title or "\r" in title:
        raise ValueError("title must be one non-empty line")
    stages = loadout_stages(cargo_mass_t, cargo_length_m, front_m)
    ballast = loadout_ballast(stages.cargo_mass_t, stages.cargo_lcg_m, tank_lcg_m,
                              initial_ballast_t, capacity_t)
    lines = ["## 1. Stages and ballast", "",
             "| Stage | Cargo front (m) | On barge (t) | Centre (m) | Aft ballast (t) "
             "| Fore ballast (t) | Within capacity |", "|---|---|---|---|---|---|---|"]
    for i, (aft, fore) in enumerate(ballast.ballast_t):
        lines.append(
            f"| {i + 1} | {stages.cargo_lcg_m[i] + stages.footprint_m[i] / 2:.1f} | {stages.cargo_mass_t[i]:.1f} | "
            f"{stages.cargo_lcg_m[i]:.2f} | {aft:.1f} | {fore:.1f} | "
            f"{'yes' if ballast.feasible[i] else 'NO'} |")
    lines += ["", "Table 1. Cargo share and ballast by stage; the barge stays level "
              "at constant displacement.", "", "## 2. Hull girder, ABS Steel Barges "
              "2024, 3-2-1", ""]
    passes = ballast.all_feasible
    girder_run = not (ballast.ballast_t < 0).any()
    if not girder_run:
        passes = False
        lines += ["Not established: a stage needs negative ballast, so no "
                  "loading condition exists for the girder check.", ""]
    else:
        girder = loadout_girder(hull_length_m, lightship_t, tank_lcg_m, tank_length_m,
                                ballast.ballast_t, stages.cargo_mass_t,
                                stages.cargo_lcg_m, stages.footprint_m)
        check = check_barge_strength(BargeDimensions(**dims), section, girder.conditions)
        rule, sec = check.rule, check.section
        rows = [("deck section modulus", "3-2-1/3.1", rule.required_sm_m3, sec.sm_deck_m3, "m3"),
                ("bottom section modulus", "3-2-1/3.1", rule.required_sm_m3, sec.sm_keel_m3, "m3"),
                ("moment of inertia", "3-2-1/5", rule.required_inertia_m4, sec.inertia_m4, "m4")]
        lines += [f"Governing {check.governing_condition}: still-water moment "
                  f"{girder.peak_t_m:.0f} t m ({rule.ms_kn_m:.0f} kN m), K = {rule.k:.3f}.",
                  "", "| Check | Clause | Required | Actual | Unit | Ratio | Result |",
                  "|---|---|---|---|---|---|---|"]
        for name, clause, req, act, unit in rows:
            ok = within_limit(req, act)
            passes = passes and ok
            lines.append(f"| {name} | {clause} | {req:.4f} | {act:.4f} | {unit} | "
                         f"{display_round(req / act, 3, 1.0)} | {'PASS' if ok else 'FAIL'} |")
        lines += ["", "Table 2. Ratio is required / actual, passing at 1.0 or less.", ""]
    # Same test as check_barge_strength's special_consideration, so the line is
    # also stated when the girder check is not run.
    ratio = dims["breadth_m"] / dims["depth_m"]
    if ratio > 4:
        shown = f"{ratio:.2f}"
        if shown == "4.00":  # never read 4.00 beside "above about 4"
            shown = repr(float(ratio))
        lines += [
            f"Not established: breadth / depth is {shown}, above about 4. ABS 3-2-1/1 "
            "accepts a ratio up to about 4 with longitudinal bulkheads and trusses "
            "arranged at suitable intervals, and a greater ratio can be specially "
            "considered; the girder checks of this section do not resolve it.", ""]
    lines.append("Not established: still-water shear stress, ABS 3-2-1/7 (still-water "
                 "bending moment and shear force calculations), is not checked; this "
                 "report has no shear flow model of the section.")
    if girder_run:
        girder_text = ("hull girder section modulus and inertia, ABS 3-2-1/3.1 and /5 "
                       "(section 2)")
    else:
        girder_text = ("hull girder section modulus and inertia, ABS 3-2-1/3.1 and /5, "
                       "not run because a stage needs negative ballast (section 2)")
    head = [f"# {title}", "", f"**{'PASS' if passes else 'FAIL'}**: ballast within "
            f"capacity at every stage (section 1) and {girder_text}. Other 3-2-1 "
            "requirements are listed in section 2 as not established.", ""]
    return "\n".join(head + lines + ["", NOTICE, ""])


def sample_report() -> str:
    """The synthetic W4 sample report (inputs above)."""
    return loadout_report(SAMPLE_BARGE, SAMPLE_SECTION, title=SAMPLE_TITLE,
                          **SAMPLE_INPUTS)
