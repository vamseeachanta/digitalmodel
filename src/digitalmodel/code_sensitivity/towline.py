"""Tug towline: required minimum breaking load for one bollard pull, through the three class rules of tug.towline.

Each rule multiplies the towline design load by its own factor, read at the
bollard pull (``digitalmodel.tug.towline.TOWLINE_RULES``):

* DNVGL-RU-SHIP Pt.5 Ch.10 Sec.11 [3.6.3] (July 2020, amended October 2020):
  K = 2.5 up to 200 kN, 2.625 - Tb/1600 up to 1000 kN, then 2.0 (Tb in kN).
* DNV Rules for Classification of Ships Pt.5 Ch.7 Sec.2 D104 Table D1 (January 2010):
  3.0 below 40 t, 3.64 - 0.8 BP/50 up to 90 t, then 2.2.
* ABS Rules for Steel Vessels Under 90 m (2014) 5-11-1/9.3: reference load 2 BP,
  without the reduction above 51 tf that is at the discretion of ABS.

The runners call ``towline_load`` and apply nothing of their own. The dynamic
factor is the module's addition and is one shared input, so it causes no spread.
"""
from __future__ import annotations

from typing import Any, Mapping

from .core import LOAD_FACTOR, REQUIRED, RESULT, CodeEntry, CodeRun, ModuleEntry, OtherCode, Step

_FUNCTION = "digitalmodel.tug.towline.towline_load"
DNV_2020 = "DNVGL-RU-SHIP Pt.5 Ch.10 (2020)"
DNV_2010 = "DNV Rules for Ships Pt.5 Ch.7 (2010)"
ABS = "ABS Steel Vessels Under 90 m (2014)"
_KEYS = {DNV_2020: "DNV", DNV_2010: "DNV-2010", ABS: "ABS"}

INPUTS: dict[str, Any] = {"bollard_pull_t": REQUIRED, "dynamic_factor": 1.0, "selected_mbl_t": None}
UNITS = {"bollard_pull_t": "t (tonnes-force)", "dynamic_factor": "-", "selected_mbl_t": "t (tonnes-force)"}


def check_inputs(inputs: Mapping[str, Any]) -> None:
    from .core import _number

    if not _number("bollard_pull_t", inputs["bollard_pull_t"]) > 0:
        raise ValueError("bollard_pull_t must be positive")
    if not _number("dynamic_factor", inputs["dynamic_factor"]) >= 1.0:
        raise ValueError("dynamic_factor must be at least 1.0")
    mbl = inputs["selected_mbl_t"]
    if mbl is not None and not _number("selected_mbl_t", mbl) > 0:
        raise ValueError("selected_mbl_t must be positive or None")


def run(code: str):
    def calculate(inputs: Mapping[str, Any]) -> CodeRun:
        from digitalmodel.tug.towline import towline_load

        out = towline_load(inputs["bollard_pull_t"], society=_KEYS[code], dynamic_factor=inputs["dynamic_factor"],
                           selected_mbl_t=inputs["selected_mbl_t"])
        steps = {
            "class factor on the design load": Step(out.safety_factor, LOAD_FACTOR),
            "towline design load": Step(out.design_load_t, RESULT, "t"),
        }
        notes = () if out.adequate is not None else ("no selected_mbl_t given, so no verdict",)
        return CodeRun(out.required_mbl_t, out.adequate, steps, out.rule, notes)
    return calculate


TOWLINE_MBL = ModuleEntry(
    module="towline_mbl",
    title="Tug towline: required minimum breaking load for one bollard pull",
    quantity="required towline minimum breaking load", unit="t", higher_is_more_onerous=True,
    source_modules=("digitalmodel.tug.towline",),
    shared_inputs=INPUTS, input_units=UNITS,
    codes=tuple(CodeEntry(code, _FUNCTION, run(code), "one class factor on the towline load")
                for code in (DNV_2020, DNV_2010, ABS)),
    other_codes=(OtherCode("Lloyd's Register", "towline_load refuses it: no rule, edition and clause on file"),),
    note="The same bollard pull goes through each class rule. The required breaking load is the design load "
         "(bollard pull times the shared dynamic factor) times the rule's factor, which each rule reads at the "
         "bollard pull. At 60 t the factors are 2.26 (DNV 2020), 2.68 (DNV 2010) and 2.0 (ABS), so the spread "
         "is the class factor alone. ABS allows a reduction above 51 tf at its discretion; it is not applied. "
         "A selected line passes when its minimum breaking load is at least the required value.",
    check_inputs=check_inputs,
)
