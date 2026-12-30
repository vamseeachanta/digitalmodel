"""Mooring line tension fatigue: API RP 2SK (2005) T-N against DNV-OS-E301 S-N (#5703).

One constant-amplitude block of tension ranges is applied to one mooring component
over the design service life. Each row gives the design fatigue utilisation: the
code's fatigue safety factor times the Miner damage. Above 1 the component fails
the code's fatigue limit state.

- API RP 2SK, 3rd edition (October 2005): T-N curve N R^M = K, 6.2.1, Eq. (6.2) and
  Table 3 (p. 25). R is the tension range over a reference breaking strength: for
  chain and connecting links the breaking strength of ORQ common chain of the same
  size, for wire rope the rope's own MBS. The predicted life is to be at least 3
  times the design service life, 7.5 (p. 31).
- DNV-OS-E301, October 2008, amended October 2009: S-N curve n_c = a_D s^-m, Ch.2
  Sec.2 F201 and Table F1 (p. 36). s is the tension range over the nominal area,
  2 pi d^2 / 4 for chain and pi d^2 / 4 for wire rope (F102, p. 36). The design
  equation 1 - d_c gamma_F >= 0, F401 (p. 38); gamma_F = 5 for an adjacent fatigue
  damage ratio d_F <= 0.8 and 5 + 3 (d_F - 0.8) / 0.2 above it, F402; 3 for lines
  regularly inspected ashore, F404. F202 gives no curve for Kenter shackles and
  bars them from long-term moorings.
- DNVGL-OS-E301 (July 2018): the S-N curves of curves.py (Ch.2 Sec.2 [6.2.1],
  Table 4), the same a_D and m as the 2008 Table F1. The 2018 text is not public;
  the caller supplies its fatigue safety factor.

Both public texts: the API RP 2SK (2005) copy incorporated by reference in 30 CFR
250 (archive.org pub.cfr.api.rp-2sk.2005) and the DNV-OS-E301 (2008/2009) copy at
rules.dnv.com/docs/pdf/DNVPM/codes/docs/2009-10/Os-E301.pdf.
"""
from __future__ import annotations

import math

from digitalmodel.common.limits import within_limit

from .core import (REQUIRED, LOAD_FACTOR, RESISTANCE, RESULT, CodeEntry, CodeRun, ModuleEntry,
                   NotAvailable, OtherCode, Step, _number)

API = "API RP 2SK (2005)"
E301_2009 = "DNV-OS-E301 (2008, amended 2009)"
E301_2018 = "DNVGL-OS-E301 (2018)"

COMPONENTS = ("stud_chain", "studless_chain", "connecting_link", "stranded_rope", "spiral_rope")
ROPES = ("stranded_rope", "spiral_rope")

#: API RP 2SK (2005) 7.5, p. 31: fatigue life at least 3 times the design service life.
API_FATIGUE_FACTOR = 3.0
#: DNV-OS-E301 (2008/2009) Ch.2 Sec.2 F402 and F404, p. 38.
E301_GAMMA_F_BASE = 5.0
E301_GAMMA_F_SLOPE = 3.0
E301_DF_KNEE = 0.8
E301_GAMMA_F_INSPECTED = 3.0

SECONDS = "s"


def gamma_f_e301_2009(adjacent_damage_ratio: float | None, inspected_ashore: bool) -> float:
    """Fatigue safety factor of DNV-OS-E301 (2008/2009) Ch.2 Sec.2 F402 and F404."""
    if not isinstance(inspected_ashore, bool):
        raise ValueError("inspected_ashore must be True or False")
    if inspected_ashore:
        return E301_GAMMA_F_INSPECTED
    if adjacent_damage_ratio is None:
        raise NotAvailable("adjacent_damage_ratio (d_F) is needed for lines not inspected ashore, "
                           "DNV-OS-E301 (2008/2009) Ch.2 Sec.2 F402")
    d_f = adjacent_damage_ratio
    if d_f <= E301_DF_KNEE:
        return E301_GAMMA_F_BASE
    return E301_GAMMA_F_BASE + E301_GAMMA_F_SLOPE * (d_f - E301_DF_KNEE) / (1.0 - E301_DF_KNEE)


def check_inputs(inputs):
    if inputs["component"] not in COMPONENTS:
        raise ValueError(f"component must be one of {COMPONENTS}")
    for name in ("diameter_mm", "tension_range_kn", "cycles_per_year", "service_life_years"):
        if _number(name, inputs[name]) <= 0:
            raise ValueError(f"{name} must be positive")
    if inputs["mbs_kn"] is not None and _number("mbs_kn", inputs["mbs_kn"]) <= 0:
        raise ValueError("mbs_kn must be positive")
    if inputs["mean_load_ratio"] is not None:
        if not 0.0 <= _number("mean_load_ratio", inputs["mean_load_ratio"]) < 1.0:
            raise ValueError("mean_load_ratio must be in [0, 1)")
    if inputs["adjacent_damage_ratio"] is not None:
        if not 0.0 <= _number("adjacent_damage_ratio", inputs["adjacent_damage_ratio"]) <= 1.0:
            raise ValueError("adjacent_damage_ratio must be in [0, 1] (F402: d_F cannot be larger than one)")
    if not isinstance(inputs["inspected_ashore"], bool):
        raise ValueError("inspected_ashore must be True or False")
    _check_gamma(inputs["gamma_f_dnvgl_2018"])
    _check_rope_cycle(inputs)


def _check_gamma(gamma_f):
    if gamma_f is not None and _number("gamma_f_dnvgl_2018", gamma_f) < 1:
        raise ValueError("gamma_f_dnvgl_2018 must be at least 1")


def _check_rope_cycle(inputs):
    """Refuse a rope cycle that cannot lie in [0, mbs_kn].

    With a known MBS, a range above it fits no mean, so it is refused even
    when the mean load ratio is missing; the mean check needs both.
    """
    if inputs["component"] not in ROPES or inputs.get("mbs_kn") is None:
        return
    if inputs["tension_range_kn"] > inputs["mbs_kn"]:
        raise ValueError("rope tension range exceeds mbs_kn: no mean keeps the tension between zero and mbs_kn")
    if inputs.get("mean_load_ratio") is None:
        return
    mean = inputs["mean_load_ratio"] * inputs["mbs_kn"]
    half_range = inputs["tension_range_kn"] / 2
    if mean < half_range or mean + half_range > inputs["mbs_kn"]:
        raise ValueError("rope tension must remain between zero and mbs_kn")


def _cycles(inputs) -> float:
    return inputs["cycles_per_year"] * inputs["service_life_years"]


def run_api(inputs) -> CodeRun:
    from digitalmodel.mooring_fatigue.curves import MOORING_CURVES, orq_breaking_strength_kN

    component = inputs["component"]
    curve = MOORING_CURVES[f"API-RP-2SK:{component}"]
    steps: dict[str, Step] = {}
    if component in ROPES:
        if inputs["mbs_kn"] is None or inputs["mean_load_ratio"] is None:
            raise NotAvailable("wire rope needs mbs_kn and mean_load_ratio (K depends on L_m, API RP 2SK 6.2.1, Table 3)")
        _check_rope_cycle(inputs)
        rbs = inputs["mbs_kn"]
        curve = curve.at_mean_load(inputs["mean_load_ratio"])
        steps["mean load ratio"] = Step(inputs["mean_load_ratio"], RESULT)
        rbs_note = "RBS is the rope MBS"
    else:
        rbs = orq_breaking_strength_kN(inputs["diameter_mm"])
        rbs_note = "RBS is the ORQ common-link breaking strength of the same size (API Spec 2F)"
    ratio = inputs["tension_range_kn"] / rbs
    n_fail = float(curve.cycles([ratio])[0])
    damage = _cycles(inputs) / n_fail
    steps.update({
        "reference breaking strength": Step(rbs, RESULT, "kN"),
        "tension range ratio": Step(ratio, RESULT),
        "curve slope": Step(curve.m, RESISTANCE),
        "T-N curve intercept": Step(curve.intercept, RESISTANCE),
        "cycles to failure": Step(n_fail, RESULT),
        "Miner damage over the service life": Step(damage, RESULT),
        "fatigue safety factor": Step(API_FATIGUE_FACTOR, LOAD_FACTOR),
    })
    utilisation = API_FATIGUE_FACTOR * damage
    return CodeRun(utilisation, within_limit(utilisation, 1.0), steps,
                   "API RP 2SK (3rd edition, October 2005) 6.2.1, Eq. (6.2), Table 3, p. 25; 7.5, p. 31",
                   (f"load variable: tension range / reference breaking strength; {rbs_note}",))


def _e301_damage(inputs) -> tuple[dict[str, Step], float]:
    from digitalmodel.mooring_fatigue.curves import MOORING_CURVES

    component = inputs["component"]
    _check_rope_cycle(inputs)
    if component == "connecting_link":
        raise NotAvailable("no S-N curve for Kenter shackles; DNV-OS-E301 (2008/2009) Ch.2 Sec.2 F202 bars them "
                           "from long-term moorings")
    curve = MOORING_CURVES[f"DNVGL-OS-E301:{component}"]
    d = inputs["diameter_mm"]
    area = (2.0 if component.endswith("chain") else 1.0) * math.pi * d**2 / 4.0
    stress = inputs["tension_range_kn"] * 1000.0 / area
    n_fail = float(curve.cycles([stress])[0])
    damage = _cycles(inputs) / n_fail
    return {
        "nominal area": Step(area, RESULT, "mm2"),
        "load variable": Step(stress, RESULT, "MPa"),
        "curve slope": Step(curve.m, RESISTANCE),
        "curve intercept": Step(curve.intercept, RESISTANCE),
        "cycles to failure": Step(n_fail, RESULT),
        "Miner damage over the service life": Step(damage, RESULT),
    }, damage


def run_e301_2009(inputs) -> CodeRun:
    steps, damage = _e301_damage(inputs)
    gamma_f = gamma_f_e301_2009(inputs["adjacent_damage_ratio"], inputs["inspected_ashore"])
    steps["fatigue safety factor"] = Step(gamma_f, LOAD_FACTOR)
    utilisation = gamma_f * damage
    clause = "F404 (inspected ashore)" if inputs["inspected_ashore"] else "F402"
    return CodeRun(utilisation, within_limit(utilisation, 1.0), steps,
                   "DNV-OS-E301 (October 2008, amended October 2009) Ch.2 Sec.2 F102, F201, Table F1, p. 36; "
                   f"F401, {clause}, p. 38",
                   ("load variable: tension range / nominal area (chain two bars, wire rope one)",))


def run_e301_2018(inputs) -> CodeRun:
    gamma_f = inputs["gamma_f_dnvgl_2018"]
    if gamma_f is None:
        raise NotAvailable("gamma_f_dnvgl_2018 is needed: the fatigue safety factor of DNVGL-OS-E301 (July 2018) "
                           "Ch.2 Sec.2 is not held (the text is not public); the caller supplies it")
    _check_gamma(gamma_f)
    steps, damage = _e301_damage(inputs)
    steps["fatigue safety factor"] = Step(gamma_f, LOAD_FACTOR)
    utilisation = gamma_f * damage
    return CodeRun(utilisation, within_limit(utilisation, 1.0), steps,
                   "DNVGL-OS-E301 (July 2018) Ch.2 Sec.2 [6.2.1], Table 4 (S-N curves); fatigue safety factor "
                   "supplied by the caller",
                   ("load variable: tension range / nominal area (chain two bars, wire rope one)",))


MOORING_LINE_FATIGUE = ModuleEntry(
    module="mooring_line_fatigue",
    title="Mooring line tension fatigue for one constant-amplitude block of tension ranges",
    quantity="design fatigue utilisation (fatigue safety factor times Miner damage)", unit="-",
    higher_is_more_onerous=True,
    source_modules=("digitalmodel.mooring_fatigue.curves",),
    shared_inputs={"component": REQUIRED, "diameter_mm": REQUIRED, "tension_range_kn": REQUIRED,
                   "cycles_per_year": REQUIRED, "service_life_years": REQUIRED, "mbs_kn": None,
                   "mean_load_ratio": None, "adjacent_damage_ratio": None, "inspected_ashore": False,
                   "gamma_f_dnvgl_2018": None},
    input_units={"diameter_mm": "mm", "tension_range_kn": "kN (double amplitude)", "cycles_per_year": "1/year",
                 "service_life_years": "year", "mbs_kn": "kN", "mean_load_ratio": "mean load / MBS",
                 "adjacent_damage_ratio": "-", "gamma_f_dnvgl_2018": "-"},
    codes=(
        CodeEntry(API, "digitalmodel.mooring_fatigue.curves.MOORING_CURVES[API-RP-2SK:*]", run_api,
                  "one factor of safety on life (3)"),
        CodeEntry(E301_2009, "digitalmodel.mooring_fatigue.curves.MOORING_CURVES[DNVGL-OS-E301:*]", run_e301_2009,
                  "single fatigue safety factor gamma_F on damage"),
        CodeEntry(E301_2018, "digitalmodel.mooring_fatigue.curves.MOORING_CURVES[DNVGL-OS-E301:*]", run_e301_2018,
                  "single fatigue safety factor on damage (caller supplied)"),
    ),
    other_codes=(
        OtherCode("DNV-OS-E301 (2008/2009) Ch.2 Sec.2 F600-F700, fibre ropes",
                  "no function: the polyester T-N curve sits in synthetic_rope_mooring_fatigue, not in curves.py"),
        OtherCode("Out-of-plane bending (E301 F206-F207)", "not in the tension-tension curves of either code"),
    ),
    note="Physics: API normalises the tension range by a breaking strength (ORQ chain of the same size for every "
         "chain grade), E301 by the nominal steel area, so the two load variables differ by the strength-to-area "
         "ratio of the component. Convention: API applies a factor of 3 on life; E301 (2008/2009) applies 5 to 8 by "
         "the adjacent-line damage ratio, or 3 for lines inspected ashore. The curves cover tension-tension fatigue "
         "of new components in sea water (chain) or protected from it (wire rope); corrosion, wear and bending at "
         "fairleads are not included.",
    check_inputs=check_inputs,
)
