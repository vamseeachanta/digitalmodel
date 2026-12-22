"""Splash-zone corrosion allowance of a carbon-steel structure: NORSOK M-001 and DNV-OS-J101.

The rules are those of ``digitalmodel.corrosion_allowance.allowance`` and the values
those of its register (``data/corrosion_basis_register.yml``), each with its clause
and ``clause_status``:

* NORSOK M-001 Rev. 4 (2004) 4.3.4: thin coating at least 5 mm, and above 17.5 years
  (design life - X) x 0.4 mm with X = 5 years (thin) or 10 years (thick coating).
* DNV-OS-J101 (2007) Sec. 11 B200: splash-zone rate 0.3 to 0.5 mm/yr (North Sea),
  times the design life less any coating credit. Both bounds are rows.

The runners call ``corrosion_allowance.allowance.evaluate`` and add no rule. A
provided allowance passes a code when it is at least that code's required value.
"""
from __future__ import annotations

from typing import Any, Mapping

from .core import DEFAULT_VALUE, REQUIRED, RESULT, CodeEntry, CodeRun, ModuleEntry, NotAvailable, OtherCode, Step

_FUNCTION = "digitalmodel.corrosion_allowance.allowance.evaluate"
NORSOK = "NORSOK M-001 Rev. 4 (2004)"
J101_LOW = "DNV-OS-J101 (2007), lower bound 0.3 mm/yr"
J101_HIGH = "DNV-OS-J101 (2007), upper bound 0.5 mm/yr"

INPUTS: dict[str, Any] = {"design_life_yr": REQUIRED, "coating": "thin", "coating_credit_yr": 0.0,
                          "provided_allowance_mm": None}
UNITS = {"design_life_yr": "years", "coating": "NORSOK M-001 4.3.4 (thin or thick)", "coating_credit_yr": "years",
         "provided_allowance_mm": "mm"}


def check_inputs(inputs: Mapping[str, Any]) -> None:
    from .core import _number

    if inputs["coating"] not in ("thin", "thick"):
        raise ValueError("coating must be 'thin' or 'thick'")
    if not _number("design_life_yr", inputs["design_life_yr"]) > 0:
        raise ValueError("design_life_yr must be positive")
    if not 0 <= _number("coating_credit_yr", inputs["coating_credit_yr"]) <= inputs["design_life_yr"]:
        raise ValueError("coating_credit_yr must be from 0 to the design life")
    provided = inputs["provided_allowance_mm"]
    if provided is not None and not _number("provided_allowance_mm", provided) > 0:
        raise ValueError("provided_allowance_mm must be positive or None")


def _basis(code: str, coating: str):
    from digitalmodel.corrosion_allowance import allowance as ca

    if code == NORSOK:
        return ca._NORSOK_THIN if coating == "thin" else ca._NORSOK_THICK
    return ca._J101_LOW if code == J101_LOW else ca._J101_HIGH


def run(code: str):
    def calculate(inputs: Mapping[str, Any]) -> CodeRun:
        from digitalmodel.common.limits import within_limit
        from digitalmodel.corrosion_allowance import allowance as ca
        from digitalmodel.corrosion_allowance.sources import load_register

        life = float(inputs["design_life_yr"])
        basis = _basis(code, inputs["coating"])
        credit = 0.0 if code == NORSOK else float(inputs["coating_credit_yr"])
        out = ca.evaluate("splash", "structure", basis, life, credit)
        if out.allowance_mm is None:
            raise NotAvailable(f"{code}: no value for {basis.note} at {life:g} years ({out.governs}); "
                               "the thick-coating minimum of 4.3.4 is not held in the register")
        if code == NORSOK:
            reg = load_register()
            credit = float(reg[f"norsok.splash.credit_{basis.coating}_coating"].require())
        steps = {
            "splash-zone corrosion rate": Step(out.rate_mm_per_yr, DEFAULT_VALUE, "mm/yr"),
            "coating credit": Step(credit, DEFAULT_VALUE, "yr"),
            "allowance by rate": Step(ca.allowance_from_rate(out.rate_mm_per_yr, life, credit), RESULT, "mm"),
        }
        provided = inputs["provided_allowance_mm"]
        verdict = None if provided is None else bool(within_limit(out.allowance_mm, provided))
        notes = (f"governed by the {out.governs}", f"clause status: {out.clause_status}")
        if provided is None:
            notes += ("no provided_allowance_mm given, so no verdict",)
        return CodeRun(out.allowance_mm, verdict, steps, f"{out.cite}; {basis.note}", notes)
    return calculate


SPLASH_CORROSION_ALLOWANCE = ModuleEntry(
    module="splash_corrosion_allowance",
    title="Splash-zone corrosion allowance of a carbon-steel structure for one design life",
    quantity="required splash-zone corrosion allowance", unit="mm", higher_is_more_onerous=True,
    source_modules=("digitalmodel.corrosion_allowance",),
    shared_inputs=INPUTS, input_units=UNITS,
    codes=(
        CodeEntry(NORSOK, _FUNCTION, run(NORSOK), "minimum and rate after a coating credit"),
        CodeEntry(J101_LOW, _FUNCTION, run(J101_LOW), "rate times design life"),
        CodeEntry(J101_HIGH, _FUNCTION, run(J101_HIGH), "rate times design life"),
    ),
    other_codes=(OtherCode("DNV-OS-F101 (2013) riser splash minimum", "a riser rule; the case is a structure"),
                 OtherCode("NORSOK M-001 thick-coating minimum", "not held in the register (to verify), so a thick "
                                                                 "coating at 17.5 years or less has no NORSOK value")),
    note="The same structure and design life go through each rule. NORSOK M-001 4.3.4 takes 0.4 mm/yr after a "
         "coating credit of 5 years (thin) or 10 years (thick), with at least 5 mm for a thin coating; DNV-OS-J101 "
         "Sec. 11 B200 takes 0.3 to 0.5 mm/yr over the design life less the coating_credit_yr input (0 by "
         "default, which NORSOK does not use). The spread is the rate and the coating credit. DNV-OS-J101 is a code "
         "for offshore wind support structures and NORSOK M-001 for petroleum structures; both state a "
         "splash-zone allowance for carbon steel, so both answer the case. The clause status of each register "
         "value is in the notes.",
    check_inputs=check_inputs,
)
