"""Fender energy a berth needs for one design ship, by the berthing-energy methods held in fender_design.

Each method runs with its own velocity, added mass, berth configuration and
abnormal (or accidental, or partial) energy factor from
``digitalmodel.hydrodynamics.fender_design.energy_by_method``. The value
compared is the design energy times the method's capacity divisor: the rated
energy a catalogue fender must have. Only PIANC WG211 has a divisor (its
material factor); it is 1.0 in the others. The runner applies no coefficient
of its own.

A case the ship, berth or keel clearance makes impossible is refused before any
method runs. A method whose own table does not cover the ship (for example the
EAU 2012 velocities, held from 5,000 DWT only) raises ``NotAvailable`` with the
method's reason, so the other methods are still compared (#7108, finding F7).
"""
from __future__ import annotations

import math
from typing import Any, Mapping

from .core import (DEFAULT_VALUE, LOAD_FACTOR, MATERIAL_FACTOR, REQUIRED, RESULT, CodeEntry, CodeRun,
                   ModuleEntry, NotAvailable, OtherCode, Step, _number)

_FD = "digitalmodel.hydrodynamics.fender_design"
PIANC2002, WG211, BS6349 = "PIANC WG33 (2002)", "PIANC WG211 (2024)", "BS 6349-4:2014"
EAU, ROM, UFC = "EAU 2012", "ROM 2.0-11 (2012)", "UFC 4-152-01 (2017 C1)"
UEDA, IS4651 = "Ueda Cm (Japan), PIANC 2002 v and factor", "IS 4651-3:1974 (withdrawn)"
METHOD_KEY = {PIANC2002: "pianc2002", WG211: "wg211", BS6349: "bs6349", EAU: "eau", ROM: "rom", UFC: "ufc",
              UEDA: "ueda", IS4651: "is4651"}

SHIP = ("displacement_t", "lbp_m", "beam_m", "draft_m", "ship_type", "dwt_t")
BERTH = ("water_depth_m", "contact_x_from_bow_m", "berthing_angle_deg", "navigation", "structure",
         "fender_deflection_m")
CASE = ("condition", "tugs", "berthings_per_year", "consequence_class", "cov_m", "multiple_contact")
INPUTS: dict[str, Any] = {
    "displacement_t": REQUIRED, "lbp_m": REQUIRED, "beam_m": REQUIRED, "draft_m": REQUIRED, "ship_type": "bulk",
    "dwt_t": REQUIRED, "water_depth_m": REQUIRED, "contact_x_from_bow_m": REQUIRED, "berthing_angle_deg": 0.0,
    "navigation": "b", "structure": "open", "fender_deflection_m": 1.0, "condition": "moderate", "tugs": True,
    "berthings_per_year": 100.0, "consequence_class": "B", "cov_m": "low", "multiple_contact": False,
    "factor_position": "smallest", "fender_rated_energy_knm": None,
}
UNITS = {"displacement_t": "t", "lbp_m": "m", "beam_m": "m", "draft_m": "m", "dwt_t": "t", "water_depth_m": "m",
         "contact_x_from_bow_m": "m", "berthing_angle_deg": "deg", "fender_deflection_m": "m",
         "berthings_per_year": "1/year", "fender_rated_energy_knm": "kNm", "navigation": "Brolsma curve a to e",
         "condition": "-", "structure": "-"}


def _case(inputs: Mapping[str, Any]):
    from digitalmodel.hydrodynamics import fender_design as fd

    ship = fd.Ship(**{k: inputs[k] for k in SHIP})
    berth = fd.Berth(**{k: inputs[k] for k in BERTH})
    return fd.Case(ship, berth, **{k: inputs[k] for k in CASE})


def check_inputs(inputs: Mapping[str, Any]) -> None:
    if inputs["factor_position"] not in ("smallest", "largest"):
        raise ValueError("factor_position must be 'smallest' or 'largest'")
    rated = inputs["fender_rated_energy_knm"]
    if rated is not None and not _number("fender_rated_energy_knm", rated) > 0:
        raise ValueError("fender_rated_energy_knm must be positive or None")
    from digitalmodel.hydrodynamics import fender_design as fd

    case = _case(inputs)  # Ship, Berth and Case refuse what the methods cannot take, with the reason
    # Errors of the case itself, common to every method: no keel clearance, a first contact off the ship
    # or on the end further from the berth. Refused here, so a method's NotAvailable never hides them.
    fd.added_mass_factor(case.ship, case.berth.water_depth_m, "pianc2002")
    fd.eccentricity(case.ship, case.berth)


def run(code: str):
    def calculate(inputs: Mapping[str, Any]) -> CodeRun:
        from digitalmodel.common.limits import within_limit
        from digitalmodel.hydrodynamics.fender_design import energy_by_method

        try:
            res = energy_by_method(_case(inputs), method=METHOD_KEY[code], factor_position=inputs["factor_position"],
                                   citations="off")
        except ValueError as exc:  # the method's own table or fit does not cover this case
            raise NotAvailable(f"{code}: {exc}") from exc
        required = res.design_energy_knm * res.capacity_divisor
        steps = {
            "berthing velocity": Step(res.velocity_m_s.value, DEFAULT_VALUE, "m/s"),
            "added mass factor": Step(res.cm.value, DEFAULT_VALUE),
            "eccentricity factor": Step(res.ce.value, DEFAULT_VALUE),
            "softness factor": Step(res.cs.value, DEFAULT_VALUE),
            "berth configuration factor": Step(res.cc.value, DEFAULT_VALUE),
            "other energy coefficients": Step(math.prod(c.value for c in res.extra), DEFAULT_VALUE),
            "abnormal or partial energy factor": Step(res.factor.value, LOAD_FACTOR),
            "fender capacity divisor": Step(res.capacity_divisor, MATERIAL_FACTOR),
            "normal berthing energy": Step(res.normal_energy_knm, RESULT, "kNm"),
            "design berthing energy": Step(res.design_energy_knm, RESULT, "kNm"),
        }
        coefficients = "; ".join(f"{c.name} {c.value:.4g} ({c.source}{', ' + c.note if c.note else ''})"
                                 for c in res.coefficients())
        notes = (f"coefficients: {coefficients}",) + tuple(res.flags)
        rated = inputs["fender_rated_energy_knm"]
        verdict = None if rated is None else bool(within_limit(required, rated))
        return CodeRun(required, verdict, steps, f"{res.label}, {_FD}.energy_by_method('{METHOD_KEY[code]}')", notes)
    return calculate


def _comparable(code: str):
    reasons = {UEDA: "PIANC 2002 with the Ueda added-mass formula: a variant of one method, not a separate code",
               IS4651: "withdrawn standard (IS 4651-3:1974); shown for comparison only"}
    return lambda inputs: reasons.get(code)


def _format(code: str) -> str:
    return {WG211: "semi-probabilistic: characteristic energy x partial energy factor, fender energy / gamma_m",
            ROM: "deterministic energy x accidental factor", UFC: "deterministic energy x accidental factor",
            IS4651: "deterministic energy, no abnormal factor"}.get(code, "deterministic energy x abnormal factor")


BERTHING_ENERGY = ModuleEntry(
    module="berthing_energy",
    title="Berthing energy: fender rated energy needed for one design ship",
    quantity="fender rated energy needed (design energy x capacity divisor)", unit="kNm",
    higher_is_more_onerous=True,
    source_modules=(_FD, "digitalmodel.hydrodynamics.berthing_energy"),
    shared_inputs=INPUTS, input_units=UNITS,
    codes=tuple(CodeEntry(code, f"{_FD}.energy_by_method", run(code), _format(code), _comparable(code))
                for code in (PIANC2002, WG211, BS6349, EAU, ROM, UFC, UEDA, IS4651)),
    other_codes=(OtherCode("PIANC WG211 (2024) fender side", "velocity, temperature, angle and tolerance factors "
                                                              "on the catalogue fender are not applied: the rated "
                                                              "energy to compare is the converted design performance"),),
    note="One ship and berth through each method with its own velocity and factor. PIANC 2002 reads the Brolsma "
         "velocity at DWT and BS 6349-4 at displacement; WG211, EAU, ROM and UFC take their own velocity from "
         "'condition' (favourable, moderate, unfavourable), and PIANC 2002 and BS 6349-4 from 'navigation' "
         "(Brolsma a to e). Set the two to describe the same approach. The abnormal factor is PIANC 2002 Table "
         "4.2.5 at 'factor_position'; BS 6349-4 uses it too because its own table is not held. Wiki citations are "
         "not checked here (citations='off').",
    check_inputs=check_inputs,
)
