"""Lift-point member in axial tension: one lift through the three lifting codes held in lifting_lug.code_checks.

Each code takes the static lift load to its own design load and checks the
member's net-section stress against its own stress limit:

* DNVGL-ST-N001 (2016-06): Table 16-1 dynamic factor, skew 1.0, 1.30 consequence and
  1.30 load factor; limit yield / 1.15 (5.9.8.4).
* DNV 2.7-3 (2011-05): Table 3-4 design factor and the 3.5.4 single lift-point factor 1.4;
  limit 0.85 x yield (3.4.3).
* API RP 2A-WSD (21st edition): 2.4.2.c minimum lift factor for a lift point,
  which includes the dynamic effect; basic allowable 0.6 x yield in tension
  (2.4.2.d, 3.2.1), no one-third increase.

The factors and limits are those of ``digitalmodel.lifting_lug.code_checks``; the
runners multiply them out and apply none of their own. The padeye bearing and
tear-out of the same lift are the ``lifting_padeye`` entry.
"""
from __future__ import annotations

from typing import Any, Mapping

from .core import LOAD_FACTOR, MATERIAL_FACTOR, REQUIRED, RESULT, CodeEntry, CodeRun, ModuleEntry, OtherCode, Step

_CC = "digitalmodel.lifting_lug.code_checks"
N001 = "DNVGL-ST-N001 (2016-06)"
D273 = "DNV 2.7-3 (2011-05)"
API = "API RP 2A-WSD (21st edition)"
_API_SITE = {"onshore": "land", "inshore": "sheltered", "offshore": "offshore"}

INPUTS: dict[str, Any] = {
    "gross_mass_t": REQUIRED, "location": "offshore", "operational_class": "R60",
    "net_area_mm2": REQUIRED, "yield_strength_mpa": REQUIRED,
}
UNITS = {"gross_mass_t": "t", "location": "-", "operational_class": "DNV 2.7-3 Table 3-4", "net_area_mm2": "mm2",
         "yield_strength_mpa": "MPa"}


def check_inputs(inputs: Mapping[str, Any]) -> None:
    from .core import _number

    if inputs["location"] not in _API_SITE:
        raise ValueError("location must be 'onshore', 'inshore' or 'offshore'")
    if inputs["operational_class"] not in ("R60", "R45", "R30"):
        raise ValueError("operational_class must be 'R60', 'R45' or 'R30'")
    for name in ("gross_mass_t", "net_area_mm2", "yield_strength_mpa"):
        if not _number(name, inputs[name]) > 0:
            raise ValueError(f"{name} must be positive")


def _factors(code: str, inputs: Mapping[str, Any]) -> tuple[float, float, str, tuple[str, ...]]:
    """(total factor on the static load, stress limit over yield, basis, notes) from code_checks."""
    import math

    from digitalmodel.lifting_lug import code_checks as cc

    mass = inputs["gross_mass_t"]
    if code == N001:
        factors = cc.n001_load_factors(mass, inputs["location"], 1.0)
        limit, clause = 1 / cc.N001_MATERIAL_FACTOR, "5.9.8.4"
    elif code == D273:
        factors = cc.dnv_273_load_factors(mass, inputs["operational_class"], 1)
        limit, clause = cc.DNV_273_STRESS_FACTOR, "3.4.3"
    else:
        out = cc.api_rp_2a_wsd_lift_load_factor(_API_SITE[inputs["location"]], "lift_point",
                                                cc._API_2A_WSD_LIFT_EDITIONS[0])
        notes = ("the 2.4.2.c factor is a minimum on the static load and includes the dynamic effect",)
        return out["load_factor"], out["tension_allowable_over_yield"], out["clause"], notes
    total = math.prod(f.value for f in factors)
    listed = "; ".join(f"{f.name} {f.value:.4g} ({f.source})" for f in factors)
    return total, limit, f"{code}, factors {listed}; stress limit {clause}", (f"factors: {listed}",)


def run(code: str):
    def calculate(inputs: Mapping[str, Any]) -> CodeRun:
        from digitalmodel.common.limits import within_limit
        from digitalmodel.lifting_lug.code_checks import G_M_S2

        total, limit, basis, notes = _factors(code, inputs)
        static_kn = inputs["gross_mass_t"] * G_M_S2
        stress = static_kn * total * 1000 / inputs["net_area_mm2"]
        allowable = limit * inputs["yield_strength_mpa"]
        utilisation = stress / allowable
        steps = {
            "total load factor on the static load": Step(total, LOAD_FACTOR),
            "stress limit over yield": Step(limit, MATERIAL_FACTOR),
            "design tension": Step(static_kn * total, RESULT, "kN"),
            "design stress": Step(stress, RESULT, "MPa"),
            "allowable stress": Step(allowable, RESULT, "MPa"),
        }
        return CodeRun(utilisation, bool(within_limit(utilisation, 1.0)), steps, basis, notes)
    return calculate


LIFT_POINT_TENSION = ModuleEntry(
    module="lift_point_tension",
    title="Lift-point member in axial tension: utilisation of the net section for one lift",
    quantity="utilisation of the net-section tension check", unit="-", higher_is_more_onerous=True,
    source_modules=(_CC,),
    shared_inputs=INPUTS, input_units=UNITS,
    codes=(
        CodeEntry(N001, f"{_CC}.n001_load_factors", run(N001), "partial factors (LRFD)"),
        CodeEntry(D273, f"{_CC}.dnv_273_load_factors", run(D273), "design factor and stress limit (WSD)"),
        CodeEntry(API, f"{_CC}.api_rp_2a_wsd_lift_load_factor", run(API), "lift factor and basic allowable (WSD)"),
    ),
    other_codes=(OtherCode("ASME BTH-1 (2023)", "no function in digitalmodel"),
                 OtherCode("DNV-ST-0378", "no function in digitalmodel")),
    note="The same lift and net section go through each code. For 40 t offshore at one lift point, N001 multiplies "
         "the static load by 2.36 and "
         "allows yield/1.15; 2.7-3 (R60) by 3.21 and allows 0.85 yield; API RP 2A-WSD by 2.0 (offshore lift point) "
         "and allows 0.6 yield. The static load is the whole gross mass times g = 9.81 m/s2 on the member. "
         "One lift point carries the whole lift. With 2 to 4 slings the codes take the static load per lift point "
         "differently (2.7-3 applies the share and sling angle, N001 the skew factor only), so that case is not "
         "compared. Net-section tension only: bending, combined stress and the welds are not checked.",
    check_inputs=check_inputs,
)
