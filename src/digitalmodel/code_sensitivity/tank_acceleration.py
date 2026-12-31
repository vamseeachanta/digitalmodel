"""Compare the rule vertical acceleration at a tank point: ABS 5C-1-3/5.7 (2014) and IACS CSR Pt 1 Ch 4 Sec 3.

Both rows give the downward acceleration felt at the point, gravity included, for
the most onerous load case of one wave-direction group:
- ABS: g cos(phi_e) cos(theta_e) + 0.71 w_v a_v over 5C-1-3/Table 1A;
- CSR: g + a_Z over 5A-4-2/Tables 4 and 6 (the ABS July 2024 Part 5A reprint).

Matched groups:
- ``head``: ABS LC1 to LC4 (mu = 0) against CSR HSM-1/2 and HSA-1/2.
- ``oblique``: ABS LC7 and LC8 (mu = 60 deg) against CSR OST and OSA, both weather sides
  (ABS waves from port as the mirror image of Table 1A, which is written for waves from starboard).
"""
from __future__ import annotations

from math import pi, sqrt

from .core import (REQUIRED, DEFAULT_VALUE, LOAD_FACTOR, RESISTANCE, RESULT, CodeEntry, CodeRun,
                   ModuleEntry, NotAvailable, OtherCode, Step, _number)

ABS = "ABS SVR (2014) 5C-1-3/5.7"
CSR = "IACS CSR Pt 1 Ch 4 Sec 3 (ABS MVR 2024 Part 5A)"

ABS_CASES = {"head": ("LC1", "LC2", "LC3", "LC4"), "oblique": ("LC7", "LC8")}
CSR_GROUPS = {"head": "HEAD_SEA", "oblique": "OBLIQUE_SEA"}

_NUMBERS = ("length_m", "beam_m", "block_coefficient", "scantling_draft_m", "draft_m", "design_speed_kn",
            "x_m", "offset_starboard_m")


def check_inputs(inputs):
    for name in _NUMBERS:
        _number(name, inputs[name])
    if inputs["sea"] not in ABS_CASES:
        raise ValueError(f"sea must be one of {sorted(ABS_CASES)}")
    if inputs["condition"] not in ("full", "ballast"):
        raise ValueError("condition must be 'full' or 'ballast'")
    if inputs["gm_m"] is not None:
        _number("gm_m", inputs["gm_m"])
    if not isinstance(inputs["bilge_keel"], bool):
        raise ValueError("bilge_keel must be True or False")
    for name in ("length_m", "beam_m", "scantling_draft_m", "draft_m"):
        if inputs[name] <= 0:
            raise ValueError(f"{name} must be positive")
    if not 0 <= inputs["x_m"] <= inputs["length_m"]:
        raise ValueError("x_m must lie within the ship length")
    if abs(inputs["offset_starboard_m"]) > inputs["beam_m"] / 2:
        raise ValueError("offset_starboard_m cannot exceed half the beam in magnitude")


def _envelope(rows):
    """(governing case, its total, the lowest total) over a dict of case -> total."""
    governing = max(rows, key=lambda name: (rows[name], name))
    return governing, rows[governing], min(rows.values())


def _envelope_preferring_starboard(rows):
    """As _envelope, but a tie goes to the case as written (waves from starboard)."""
    governing = max(rows, key=lambda name: (rows[name], " " not in name, name))
    return governing, rows[governing], min(rows.values())


def run_abs(inputs):
    from digitalmodel.naval_architecture import abs_tank_accelerations as m

    try:
        ship = m.ShipParticulars(
            length_m=inputs["length_m"], beam_m=inputs["beam_m"], block_coefficient=inputs["block_coefficient"],
            scantling_draft_m=inputs["scantling_draft_m"], draft_m=inputs["draft_m"],
            design_speed_kn=inputs["design_speed_kn"], condition=inputs["condition"], gm_m=inputs["gm_m"])
        motion = m.motions(ship)
    except ValueError as exc:
        raise NotAvailable(str(exc)) from exc
    # a_v = C_v k_v a_0 g (5C-1-3/5.7.1(c)) does not use the height; it enters only a_l and a_t.
    # Table 1A is written with the waves from starboard. Waves from port are taken as the mirror
    # image (hull symmetric about the centreline): the case at the mirrored point. The CSR row has
    # both weather sides (its P and S cases), so the envelope here covers both as well.
    offset = inputs["offset_starboard_m"]
    sides = {"": offset, " with waves from port": -offset}
    points = {c + side: dict(x_m=inputs["x_m"], height_above_waterline_m=0.0, offset_starboard_m=z)
              for side, z in sides.items() for c in ABS_CASES[inputs["sea"]]}
    results = {name: m.vertical_acceleration(ship, case=name.split()[0], **point) for name, point in points.items()}
    governing, total, lowest = _envelope_preferring_starboard({c: r.total for c, r in results.items()})
    r = results[governing]
    case = m.TABLE_1A[governing.split()[0]]
    acc = m.point_accelerations(ship, heading_deg=case.heading_deg, **points[governing])
    steps = {
        "g": Step(m.G_M_S2, DEFAULT_VALUE, "m/s2"),
        "a0 constant": Step(1.3, RESISTANCE),
        "roll period constant": Step(2.0, RESISTANCE, "s/m^0.5"),
        "acceleration parameter a0": Step(acc.a0, RESULT),
        "pitch angle": Step(motion.pitch_deg, RESULT, "deg"),
        "pitch period": Step(motion.pitch_period_s, RESULT, "s"),
        "roll angle": Step(motion.roll_deg, RESULT, "deg"),
        "roll period": Step(motion.roll_period_s, RESULT, "s"),
        "combination factor on the dynamic term": Step(m.COMBINATION_FACTOR * abs(case.w_v), LOAD_FACTOR),
        "gravity component": Step(r.gravity, RESULT, "m/s2"),
        "dynamic vertical acceleration": Step(r.dynamic, RESULT, "m/s2"),
        "lowest total over the cases": Step(lowest, RESULT, "m/s2"),
    }
    return CodeRun(total, None, steps,
                   "ABS Steel Vessel Rules (July 2014) 5C-1-3/5.7.1(a)-(c), pp. 29-31; 5.7.2(a), pp. 31-32; "
                   "Table 1A, p. 39",
                   (f"governing case {governing} (of {', '.join(ABS_CASES[inputs['sea']])}, "
                    "waves from either side)",
                    "strength formulation, C_dp = 1.0 (rectangular tank, 5C-1-3/5.7.2(d)); "
                    "Table 1A is written with the waves from starboard; waves from port are its mirror image"))


def run_csr(inputs):
    from digitalmodel.naval_architecture import csr_tank_accelerations as m

    try:
        kr, gm_table = m.oil_tanker_kr_gm(inputs["beam_m"], inputs["draft_m"], inputs["scantling_draft_m"],
                                          ballast=inputs["condition"] == "ballast")
        ship = m.CsrShip(
            length_m=inputs["length_m"], beam_m=inputs["beam_m"], block_coefficient=inputs["block_coefficient"],
            scantling_draft_m=inputs["scantling_draft_m"], draft_m=inputs["draft_m"], roll_radius_m=kr,
            gm_m=inputs["gm_m"] if inputs["gm_m"] is not None else gm_table, bilge_keel=inputs["bilge_keel"])
        motion = m.motions(ship)
    except ValueError as exc:
        raise NotAvailable(str(exc)) from exc
    cases = getattr(m, CSR_GROUPS[inputs["sea"]])
    # 5A-1-4/3.6.1: y is positive to port; the shared input is positive to starboard.
    results = m.vertical_acceleration_cases(ship, inputs["x_m"], -inputs["offset_starboard_m"], cases)
    governing, total, lowest = _envelope({c: r.total for c, r in results.items()})
    r = results[governing]
    steps = {
        "g": Step(m.G_M_S2, DEFAULT_VALUE, "m/s2"),
        "a0 constant": Step(1.58, RESISTANCE),
        "roll period constant": Step(2.3 * pi / sqrt(m.G_M_S2), RESISTANCE, "s/m^0.5"),
        "acceleration parameter a0": Step(motion.a0, RESULT),
        "pitch angle": Step(motion.pitch_deg, RESULT, "deg"),
        "pitch period": Step(motion.pitch_period_s, RESULT, "s"),
        "roll angle": Step(motion.roll_deg, RESULT, "deg"),
        "roll period": Step(motion.roll_period_s, RESULT, "s"),
        "heave acceleration": Step(motion.heave, RESULT, "m/s2"),
        "roll acceleration": Step(motion.roll_acc, RESULT, "rad/s2"),
        "pitch acceleration": Step(motion.pitch_acc, RESULT, "rad/s2"),
        "C_ZH": Step(r.factors.c_zh, LOAD_FACTOR),
        "C_ZR": Step(r.factors.c_zr, LOAD_FACTOR),
        "C_ZP": Step(r.factors.c_zp, LOAD_FACTOR),
        "gravity component": Step(r.gravity, RESULT, "m/s2"),
        "dynamic vertical acceleration": Step(r.a_z, RESULT, "m/s2"),
        "lowest total over the cases": Step(lowest, RESULT, "m/s2"),
    }
    return CodeRun(total, None, steps,
                   "IACS CSR Pt 1 Ch 4 Sec 3 [2.1], [2.2], [3.2.4] as ABS Marine Vessel Rules (July 2024) "
                   "5A-4-3, pp. 205-210; load combination factors 5A-4-2/Tables 4 and 6, pp. 195-198; "
                   "k_r and GM 5A-4-3/Table 1, p. 207",
                   (f"governing case {governing} (of {', '.join(cases)})",
                    f"strength assessment, extreme sea loads (f_ps = 1.0); f_T = {ship.f_t:.3f}; "
                    f"k_r = {kr:.3f} m, GM = {ship.gm_m:.3f} m; bilge keel f_BK = {ship.f_bk}"))


TANK_VERTICAL_ACCELERATION = ModuleEntry(
    module="tank_vertical_acceleration",
    title="Rule vertical acceleration at a tank point, gravity included",
    quantity="largest downward acceleration felt at the point over the matched load cases", unit="m/s2",
    higher_is_more_onerous=True,
    source_modules=("digitalmodel.naval_architecture.abs_tank_accelerations",
                    "digitalmodel.naval_architecture.csr_tank_accelerations"),
    shared_inputs={"length_m": REQUIRED, "beam_m": REQUIRED, "block_coefficient": REQUIRED,
                   "scantling_draft_m": REQUIRED, "draft_m": REQUIRED, "design_speed_kn": REQUIRED,
                   "x_m": REQUIRED, "offset_starboard_m": REQUIRED,
                   "sea": REQUIRED, "condition": "full", "gm_m": None, "bilge_keel": True},
    input_units={"length_m": "m", "beam_m": "m", "block_coefficient": "-", "scantling_draft_m": "m",
                 "draft_m": "m", "design_speed_kn": "kn", "x_m": "m forward of the aft end of L",
                 "offset_starboard_m": "m", "gm_m": "m"},
    codes=(CodeEntry(ABS, "digitalmodel.naval_architecture.abs_tank_accelerations.vertical_acceleration",
                     run_abs, "rule design acceleration, 0.71 combination factor"),
           CodeEntry(CSR, "digitalmodel.naval_architecture.csr_tank_accelerations.vertical_acceleration",
                     run_csr, "rule design acceleration, load combination factors per equivalent design wave")),
    other_codes=(
        OtherCode("DNV-RU-SHIP Pt 3 Ch 4 Sec 3", "not established: the current rule text needs a Veracity sign-in "
                  "and the public PDF links do not resolve; its harmonisation with CSR is not verified"),
        OtherCode("ABS MVR (2024) 5C-1-4/7.5.1", "no function: abs_tank_accelerations follows the 2014 clause "
                  "(the 2023 text is the same; 2024 renames the axes and takes g = 9.807 m/s2)"),
        OtherCode("CSR FSM, BSR and BSP cases", "no matched ABS group: ABS Table 1A has no following-sea case, and "
                  "the beam-sea comparison is not offered here")),
    note="Mapping: x is measured forward of the aft end of L in both (ABS: aft perpendicular). CSR y is positive to "
         "port, so y = -offset_starboard_m. Neither ABS a_v nor CSR a_Z uses the height of the point. CSR pitch is "
         "positive bow down, ABS pitch positive bow up; each code's own load-case signs are used. Gravity: ABS reduces it by "
         "cos(phi_e) cos(theta_e); CSR keeps g in the vertical and puts the angle terms in a_X and a_Y "
         "(5A-4-3/3.1.1, 3.2). CSR a_Z adds to g in the tank pressure (5A-4-6/1.3.1), as ABS a_v does. "
         "k_r and GM: ABS 5C-1-3/5.7.1(b) and CSR 5A-4-3/Table 1, unless gm_m is given. These are rule design "
         "values, not seakeeping predictions; the CSR heading correction f_beta of the pressure is not applied.",
    check_inputs=check_inputs,
)
