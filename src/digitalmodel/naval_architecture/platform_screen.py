"""Floating platform feasibility screen: hull, mooring, riser and sea state in one pass.

One input describes the platform once; four engines run in order and pass their
results on:

1. **mooring** (:func:`spread_mooring_screen.screen`): the intact mean offset under
   the steady load, the offset with the worst line lost, the line safety factors,
   and the vertical pull of the lines at the fairleads;
2. **stability** (:func:`semisub_stability.semisub_stability`): the hull at the
   stated draft, carrying its weight plus the mooring vertical pull (at the
   fairleads) and the riser top tension (at the tensioner) as added weights; the
   ballast needed to reach the draft and the GM follow;
3. **heave** (:func:`semisub_heave.heave_screen`): the hull's boxes at the draft,
   with the mass of the weight plus that ballast; the heave RAO at the stated wave
   period times half the design wave height (1.86 Hs, capped at 0.78 h) is the
   heave amplitude;
4. **riser travel** (:func:`heave_response.riser_travel`): the heave amplitude and
   the mooring offsets (intact, then worst line lost) go into the travel budget at
   the tensioner.

The weight and the draft are checked for agreement: the weight plus the vertical
loads must not exceed the displacement at the draft (else ballast would be
negative), and the ballast needed must fit the tanks with the largest tank
unavailable.

The result is one table: each check with its value, limit, margin, utilisation and
verdict, and the check that governs (largest utilisation). A refused engine gives
``not evaluated`` with its reason, and so does every check that needs its result;
the overall verdict is then not PASS. The governing check's margin is varied by
water depth, draft and riser stroke, each by the same fraction in turn, and the
input that moves it most is named.

Screening only: quasi-static mooring, linear heave, peaks added arithmetically.
"""

from __future__ import annotations

import copy
import json
import math
from pathlib import Path
from typing import Any, Mapping, Optional

from digitalmodel.common.limits import within_limit
from digitalmodel.common.validate import finite
from digitalmodel.drilling_riser.heave_response import RiserTravelInput, riser_travel
from digitalmodel.marine_ops.marine_engineering.mooring_analysis.spread_mooring_screen import (
    screen as mooring_screen,
)
from digitalmodel.wind_energy.waves import design_wave

from .semisub_heave import G, HeaveInput, heave_screen, members_from_semi
from .semisub_stability import SemiInput, ballast_balance, box_volume_below, semisub_stability

PASS, FAIL, NOT_EVALUATED = "PASS", "FAIL", "NOT EVALUATED"

METHOD = {
    "order": "mooring, stability, heave, riser travel; each engine's result feeds the next",
    "vertical_loads": (
        "the mooring vertical pull sqrt(T_fairlead^2 - H^2) of every line in the intact case and "
        "the riser top tension act as added weights at the fairlead and tensioner positions "
        "(height for KG, longitudinal position for LCG); "
        "N are converted to t with g = 9.80665 m/s2"
    ),
    "heave_mass": "weight plus the ballast needed for the draft (the vertical loads are not mass)",
    "heave_amplitude": (
        "heave RAO at the stated wave period times half the design wave height, "
        "H = 1.86 Hs capped at 0.78 h (wind_energy.waves.design_wave)"
    ),
    "riser_length": "water depth - wellhead height above the seabed + tensioner elevation above "
                    "the still waterline",
    "riser_offsets": "steady offset from the mooring (intact mean offset; largest offset with one "
                     "line lost); the dynamic offset is an input",
    "utilisation": "value / limit for a maximum, limit / value for a minimum; the largest governs",
    "governing_margin": "1 - the largest utilisation (dimensionless)",
    "limits": (
        "screening only; quasi-static mooring with no transient after a break; linear heave with "
        "the RAO at one period; all travel parts add arithmetically; vertical loads are treated as "
        "weights for GM; the heave RAO is not re-evaluated with the riser and mooring stiffness"
    ),
}

#: Fraction by which each sensitivity input is varied, up and down, one at a time.
SENSITIVITY_STEP = 0.05
SENSITIVITY_INPUTS = ("water_depth_m", "draft_m", "riser_stroke")

REQUIRED = ("water_depth_m", "hull", "heave", "mooring", "riser", "sea_state", "criteria")
RISER_REQUIRED = (
    "wellhead_height_m", "tensioner_elevation_m", "tensioner_x_m", "top_tension_n", "weight_in_water_n_m",
    "axial_stiffness_n", "draft_change_m", "up_travel_available_m", "down_travel_available_m",
    "neutral_position_basis",
)
SEA_STATE_REQUIRED = ("hs_m", "period_s", "tide_amplitude_m", "dynamic_offset_m")
CRITERIA_REQUIRED = ("gm_min_m", "mooring_sf_intact_min", "mooring_sf_line_lost_min")
MOORING_REQUIRED = ("lines", "load")


def _require(mapping: Any, keys: tuple[str, ...], where: str) -> None:
    if not isinstance(mapping, Mapping):
        raise ValueError(f"{where} must be a mapping")
    missing = [k for k in keys if mapping.get(k) is None]
    if missing:
        raise ValueError(f"{where}: missing input {', '.join(missing)}")


ALLOWED = {
    "platform_screen": set(REQUIRED),
    "hull": {"pontoon", "column_length_m", "column_width_m", "column_spacing_long_m",
             "column_spacing_trans_m", "column_top_m", "pontoon_width_m", "pontoon_height_m",
             "draft_m", "weight_t", "kg_m", "lcg_m", "tanks", "compartments", "rho_t_m3"},
    "heave": {"added_mass_t", "pontoon_added_mass_coefficient", "coefficient_source",
              "damping_kn_s_m", "heading_deg"},
    "mooring": {"lines", "load", "hull_points"},
    "riser": set(RISER_REQUIRED),
    "sea_state": set(SEA_STATE_REQUIRED),
    "criteria": set(CRITERIA_REQUIRED) | {"flooded_heel_max_deg"},
}


def _refuse_unknown(mapping: Mapping, where: str) -> None:
    unknown = sorted(map(str, set(mapping) - ALLOWED[where]))
    if unknown:
        raise ValueError(f"{where}: unknown input {', '.join(unknown)}")


def validate(inputs: Mapping) -> None:
    """Refuse a missing or unknown input by name before any engine runs.

    The water depth is stated once, at the top level; the mooring takes it from there.
    """
    _require(inputs, REQUIRED, "platform_screen")
    _refuse_unknown(inputs, "platform_screen")
    for section in ("hull", "heave", "mooring", "riser", "sea_state", "criteria"):
        _require(inputs[section], (), section)
        _refuse_unknown(inputs[section], section)
    _require(inputs["hull"], ("draft_m", "weight_t", "kg_m"), "hull")
    _require(inputs["riser"], RISER_REQUIRED, "riser")
    _require(inputs["sea_state"], SEA_STATE_REQUIRED, "sea_state")
    _require(inputs["criteria"], CRITERIA_REQUIRED, "criteria")
    _require(inputs["mooring"], MOORING_REQUIRED, "mooring")
    try:
        finite("hs_m", inputs["sea_state"]["hs_m"])
        for key in ("mooring_sf_intact_min", "mooring_sf_line_lost_min"):
            if finite(key, inputs["criteria"][key]) < 1:
                raise ValueError(f"{key} must be at least 1")
    except TypeError as exc:
        raise ValueError(str(exc)) from exc
    if inputs["hull"].get("compartments") and inputs["criteria"].get("flooded_heel_max_deg") is None:
        raise ValueError("criteria: missing input flooded_heel_max_deg (compartments are listed)")


# -- one table row -----------------------------------------------------------------------------
def _row(check: str, engine: str, value: float, limit: float, kind: str, unit: str) -> dict:
    """``kind`` is ``max`` (value must not exceed limit) or ``min`` (value must reach limit)."""
    if kind == "max":
        margin, ok = limit - value, within_limit(value, limit)
        util = value / limit if limit != 0 else math.inf
    else:
        margin, ok = value - limit, within_limit(limit, value)
        util = limit / value if value > 0 else math.inf
    return {"check": check, "engine": engine, "value": value, "limit": limit, "kind": kind,
            "unit": unit, "margin": margin, "utilisation": util, "verdict": PASS if ok else FAIL,
            "reason": None}


def _not_evaluated(check: str, engine: str, kind: str, unit: str, reason: str,
                   limit: Optional[float] = None) -> dict:
    return {"check": check, "engine": engine, "value": None, "limit": limit, "kind": kind,
            "unit": unit, "margin": None, "utilisation": None, "verdict": NOT_EVALUATED,
            "reason": reason}


def _tonnes(force_n: float) -> float:
    return force_n / (G * 1000.0)


# -- the four engines in order -----------------------------------------------------------------
def _mooring_inputs(inputs: Mapping) -> dict:
    data = copy.deepcopy(dict(inputs["mooring"]))
    data["water_depth"] = inputs["water_depth_m"]
    return data


def _stability_inputs(inputs: Mapping, mooring: dict) -> tuple[dict, dict]:
    """Hull inputs with the vertical loads added as weights; and the load breakdown."""
    hull = copy.deepcopy(dict(inputs["hull"]))
    riser = inputs["riser"]
    draft = float(hull["draft_m"])
    fairleads = {str(line["name"]): line["fairlead"] for line in inputs["mooring"]["lines"]}
    weight = float(hull["weight_t"])
    moments = weight * float(hull["kg_m"])  # vertical moment about the keel
    long_moments = weight * float(hull.get("lcg_m") or 0.0)  # longitudinal, about the centre
    pull_t = 0.0
    for row in mooring["intact"]["lines"]:
        vertical = math.sqrt(max(row["fairlead_tension_N"] ** 2 - row["horizontal_tension_N"] ** 2, 0.0))
        t = _tonnes(vertical)
        pull_t += t
        x, _, z = (float(v) for v in fairleads[row["line"]])
        moments += t * (draft + z)
        long_moments += t * x
    riser_t = _tonnes(float(riser["top_tension_n"]))
    moments += riser_t * (draft + float(riser["tensioner_elevation_m"]))
    long_moments += riser_t * float(riser["tensioner_x_m"])
    total = weight + pull_t + riser_t
    hull["weight_t"] = total
    hull["kg_m"] = moments / total
    hull["lcg_m"] = long_moments / total
    return hull, {"weight_t": weight, "mooring_vertical_t": pull_t, "riser_tension_t": riser_t,
                  "total_t": total, "kg_with_loads_m": moments / total,
                  "lcg_with_loads_m": long_moments / total}


def _heave_inputs(inputs: Mapping, semi: SemiInput, mass_t: float) -> HeaveInput:
    heave = dict(inputs["heave"])
    extra = {k: heave[k] for k in ("added_mass_t", "pontoon_added_mass_coefficient",
                                   "coefficient_source", "damping_kn_s_m", "heading_deg")
             if heave.get(k) is not None}
    return HeaveInput(members=members_from_semi(semi), mass_t=mass_t,
                      water_depth_m=float(inputs["water_depth_m"]), rho_t_m3=semi.rho_t_m3, **extra)


def _riser_inputs(inputs: Mapping, steady_offset_m: float, heave_amplitude_m: float) -> dict:
    riser, sea = inputs["riser"], inputs["sea_state"]
    length = (float(inputs["water_depth_m"]) - float(riser["wellhead_height_m"])
              + float(riser["tensioner_elevation_m"]))
    return {
        "riser_length_m": length,
        "top_tension_n": riser["top_tension_n"],
        "weight_in_water_n_m": riser["weight_in_water_n_m"],
        "axial_stiffness_n": riser["axial_stiffness_n"],
        "steady_offset_m": steady_offset_m,
        "dynamic_offset_m": sea["dynamic_offset_m"],
        "heave_amplitude_m": heave_amplitude_m,
        "tide_amplitude_m": sea["tide_amplitude_m"],
        "draft_change_m": riser["draft_change_m"],
        "up_travel_available_m": riser["up_travel_available_m"],
        "down_travel_available_m": riser["down_travel_available_m"],
        "neutral_position_basis": riser["neutral_position_basis"],
    }


def _run(inputs: Mapping, mooring_cache: Optional[dict] = None) -> dict:
    """Run the engines in order; return the table rows and each engine's figures.

    ``mooring_cache`` maps the mooring inputs (as JSON) to a result already computed, so a
    sensitivity case that leaves the mooring unchanged does not solve it again.
    """
    crit = inputs["criteria"]
    rows: list[dict] = []
    engines: dict[str, Any] = {}

    # 1. mooring
    mooring_in = _mooring_inputs(inputs)
    key = json.dumps(mooring_in, sort_keys=True, default=str)
    try:
        if mooring_cache is not None and key in mooring_cache:
            mooring = mooring_cache[key]
        else:
            mooring = mooring_screen(mooring_in)
            if mooring_cache is not None:
                mooring_cache[key] = mooring
    except ValueError as exc:
        mooring, mooring_reason = None, f"mooring refused: {exc}"
    if mooring is None:
        engines["mooring"] = {"refused": mooring_reason}
        rows += [
            _not_evaluated("mooring safety factor, intact", "mooring", "min", "-", mooring_reason,
                           crit["mooring_sf_intact_min"]),
            _not_evaluated("mooring safety factor, worst line lost", "mooring", "min", "-",
                           mooring_reason, crit["mooring_sf_line_lost_min"]),
        ]
    else:
        engines["mooring"] = {
            "intact_offset_m": mooring["intact"]["offset_m"],
            "intact_min_safety_factor": mooring["intact"]["min_safety_factor"],
            "worst_line_to_lose": mooring["worst_line_to_lose"],
            "worst_case_min_safety_factor": mooring["worst_case_min_safety_factor"],
            "largest_offset_line_lost": mooring["largest_offset_line_lost"],
            "largest_offset_m": mooring["largest_offset_m"],
        }
        rows += [
            _row("mooring safety factor, intact", "mooring", mooring["intact"]["min_safety_factor"],
                 float(crit["mooring_sf_intact_min"]), "min", "-"),
            _row("mooring safety factor, worst line lost", "mooring",
                 mooring["worst_case_min_safety_factor"], float(crit["mooring_sf_line_lost_min"]),
                 "min", "-"),
        ]

    # 2. stability, with the vertical loads; weight and draft agreement
    stab_checks = [("GM, intact", "min", "m", crit["gm_min_m"]),
                   ("weight plus vertical loads within the displacement at the draft", "max", "t", None),
                   ("ballast needed within the tanks, largest tank unavailable", "max", "t", None)]
    if inputs["hull"].get("compartments"):
        stab_checks.append(("flooded equilibrium heel, worst compartment", "max", "deg",
                            crit["flooded_heel_max_deg"]))
    semi = stab = loads = bal = None
    reason = "needs the mooring vertical pull; " + engines["mooring"]["refused"] if mooring is None else None
    if mooring is not None:
        try:
            hull, loads = _stability_inputs(inputs, mooring)
            semi = SemiInput.from_dict(hull)
        except ValueError as exc:
            reason = f"stability refused: {exc}"
    if semi is None:
        engines["stability"] = {"refused": reason}
        rows += [_not_evaluated(c, "stability", k, u, reason, None if lim is None else float(lim))
                 for c, k, u, lim in stab_checks]
    else:
        # Weight and draft agreement from the hull geometry alone (the same displacement and
        # ballast balance the stability engine uses), so it stands if the float is refused.
        disp = semi.rho_t_m3 * box_volume_below(semi, semi.draft_m)
        bal = ballast_balance(semi, disp)
        engines["stability"] = {
            "loads": loads, "displacement_t": disp, "ballast_required_t": bal.required_t,
            "ballast_usable_with_one_unavailable_t": bal.usable_with_one_unavailable_t,
            "worst_unavailable_tank": bal.worst_unavailable_tank,
        }
        try:
            stab = semisub_stability(semi)
        except ValueError as exc:
            reason = f"stability refused: {exc}"
            engines["stability"]["refused"] = reason
        if stab is None:
            rows.append(_not_evaluated("GM, intact", "stability", "min", "m", reason, float(crit["gm_min_m"])))
        else:
            engines["stability"].update(gm_trans_m=stab.gm_trans_m, kg_m=stab.kg_m,
                                        free_surface_correction_m=stab.free_surface_correction_m,
                                        notes=list(stab.notes))
            rows.append(_row("GM, intact", "stability", stab.gm_trans_m, float(crit["gm_min_m"]), "min", "m"))
        rows.append(_row("weight plus vertical loads within the displacement at the draft",
                         "stability", loads["total_t"], disp, "max", "t"))
        if bal.required_t < 0:
            rows.append(_not_evaluated(
                "ballast needed within the tanks, largest tank unavailable", "stability", "max", "t",
                "the weight plus vertical loads exceed the displacement at the draft; no ballast "
                "can reach it", bal.usable_with_one_unavailable_t))
        else:
            rows.append(_row("ballast needed within the tanks, largest tank unavailable", "stability",
                             bal.required_t, bal.usable_with_one_unavailable_t, "max", "t"))
        if inputs["hull"].get("compartments"):
            check = "flooded equilibrium heel, worst compartment"
            limit = float(crit["flooded_heel_max_deg"])
            if stab is None:
                rows.append(_not_evaluated(check, "stability", "max", "deg", reason, limit))
            else:
                heels = [f.equilibrium_heel_deg for f in stab.flooded]
                if any(h is None for h in heels):
                    missing = [f.compartment for f in stab.flooded if f.equilibrium_heel_deg is None]
                    rows.append(_not_evaluated(check, "stability", "max", "deg",
                                               f"no flooded equilibrium found for {', '.join(missing)}",
                                               limit))
                else:
                    rows.append(_row(check, "stability", max(abs(h) for h in heels), limit, "max", "deg"))
                engines["stability"]["flooded_heel_deg"] = {f.compartment: f.equilibrium_heel_deg
                                                            for f in stab.flooded}

    # 3. heave
    heave_amplitude = None
    if bal is None:
        reason = "needs the hull; " + engines["stability"]["refused"]
    elif bal.required_t < 0:
        reason = "the weight and draft do not agree (ballast would be negative)"
    else:
        try:
            mass = loads["weight_t"] + bal.required_t
            sea = inputs["sea_state"]
            heave = heave_screen(_heave_inputs(inputs, semi, mass), (float(sea["period_s"]),))
            height, capped = design_wave(float(sea["hs_m"]), float(inputs["water_depth_m"]))
            rao = None if heave.rao_m_m is None else heave.rao_m_m[0]
            engines["heave"] = {"mass_t": mass, "natural_period_s": heave.natural_period_s,
                                "added_mass_t": heave.added_mass_t, "period_s": float(sea["period_s"]),
                                "rao_m_m": rao, "design_wave_height_m": height,
                                "design_wave_capped": capped, "notes": list(heave.notes)}
            if rao is None:
                reason = ("heave refused: " + (heave.refused or "; ".join(heave.notes)
                                               or "no RAO at the wave period"))
            else:
                heave_amplitude = rao * height / 2.0
                engines["heave"]["heave_amplitude_m"] = heave_amplitude
                reason = None
        except ValueError as exc:
            reason = f"heave refused: {exc}"
    if heave_amplitude is None:
        engines.setdefault("heave", {})["refused"] = reason

    # 4. riser travel, intact and worst line lost
    riser_checks = [("riser up travel", "up"), ("riser down travel, intact", "down"),
                    ("riser down travel, worst line lost", "down")]
    up_lim = float(inputs["riser"]["up_travel_available_m"])
    down_lim = float(inputs["riser"]["down_travel_available_m"])
    if heave_amplitude is None:
        rreason = "needs the heave amplitude; " + reason
        engines["riser"] = {"refused": rreason}
        rows += [_not_evaluated(c, "riser", "max", "m", rreason, up_lim if d == "up" else down_lim)
                 for c, d in riser_checks]
    else:
        try:
            intact = riser_travel(RiserTravelInput.from_mapping(
                _riser_inputs(inputs, mooring["intact"]["offset_m"], heave_amplitude)))
            lost = riser_travel(RiserTravelInput.from_mapping(
                _riser_inputs(inputs, mooring["largest_offset_m"], heave_amplitude)))
        except ValueError as exc:
            rreason = f"riser refused: {exc}"
            engines["riser"] = {"refused": rreason}
            rows += [_not_evaluated(c, "riser", "max", "m", rreason, up_lim if d == "up" else down_lim)
                     for c, d in riser_checks]
        else:
            engines["riser"] = {
                "riser_length_m": _riser_inputs(inputs, 0.0, 0.0)["riser_length_m"],
                "intact": {"up_parts_m": intact.up_parts_m, "down_parts_m": intact.down_parts_m,
                           "up_travel_m": intact.up_travel_m, "down_travel_m": intact.down_travel_m,
                           "verdict": intact.verdict},
                "worst_line_lost": {"down_parts_m": lost.down_parts_m,
                                    "down_travel_m": lost.down_travel_m, "verdict": lost.verdict},
            }
            rows += [
                _row("riser up travel", "riser", intact.up_travel_m, up_lim, "max", "m"),
                _row("riser down travel, intact", "riser", intact.down_travel_m, down_lim, "max", "m"),
                _row("riser down travel, worst line lost", "riser", lost.down_travel_m, down_lim,
                     "max", "m"),
            ]
    return {"table": rows, "engines": engines}


def _overall(rows: list[dict]) -> tuple[str, Optional[dict]]:
    evaluated = [r for r in rows if r["verdict"] != NOT_EVALUATED]
    governing = max(evaluated, key=lambda r: r["utilisation"]) if evaluated else None
    if any(r["verdict"] == FAIL for r in rows):
        return FAIL, governing
    if len(evaluated) < len(rows):
        return NOT_EVALUATED, governing
    return PASS, governing


def _varied(inputs: Mapping, name: str, factor: float) -> dict:
    data = copy.deepcopy(dict(inputs))
    if name == "water_depth_m":
        data["water_depth_m"] = float(data["water_depth_m"]) * factor
    elif name == "draft_m":
        old = float(data["hull"]["draft_m"])
        new = old * factor
        data["hull"]["draft_m"] = new
        # The fairleads and the tensioner are fixed on the hull: they sink with the draft.
        for line in data["mooring"]["lines"]:
            if not isinstance(line.get("fairlead"), (list, tuple)) or len(line["fairlead"]) != 3:
                raise ValueError("fairlead requires three coordinates")
            line["fairlead"] = [line["fairlead"][0], line["fairlead"][1],
                                float(line["fairlead"][2]) - (new - old)]
        data["riser"]["tensioner_elevation_m"] = float(data["riser"]["tensioner_elevation_m"]) - (new - old)
    elif name == "riser_stroke":
        for key in ("up_travel_available_m", "down_travel_available_m"):
            data["riser"][key] = float(data["riser"][key]) * factor
    else:  # pragma: no cover - guarded by SENSITIVITY_INPUTS
        raise ValueError(name)
    return data


def _governing_margin(rows: list[dict]) -> Optional[float]:
    _, gov = _overall(rows)
    return None if gov is None else 1.0 - gov["utilisation"]


def sensitivity(inputs: Mapping, base_rows: list[dict], step: float = SENSITIVITY_STEP,
                mooring_cache: Optional[dict] = None) -> dict:
    """Vary water depth, draft and riser stroke by ``step`` up and down, one at a time.

    The governing margin is ``1 - the largest utilisation`` of each varied case, whichever
    check governs it; the input with the largest change, up or down, is named.
    """
    cache = {} if mooring_cache is None else mooring_cache
    base = _governing_margin(base_rows)
    _, base_gov = _overall(base_rows)
    out: dict[str, Any] = {"step_fraction": step, "base_governing_margin": base,
                           "base_governing_check": None if base_gov is None else base_gov["check"],
                           "inputs": {}}
    swings = {}
    for name in SENSITIVITY_INPUTS:
        entry = {}
        for label, factor in (("down", 1.0 - step), ("up", 1.0 + step)):
            try:
                rows = _run(_varied(inputs, name, factor), cache)["table"]
            except ValueError as exc:
                entry[label] = {"refused": str(exc)}
                continue
            verdict, gov = _overall(rows)
            margin = _governing_margin(rows)
            entry[label] = {"governing_check": None if gov is None else gov["check"],
                            "governing_margin": margin, "overall": verdict,
                            "change": None if margin is None or base is None else margin - base}
        changes = [abs(v["change"]) for v in entry.values() if v.get("change") is not None]
        entry["largest_change"] = max(changes) if changes else None
        if changes:
            swings[name] = max(changes)
        out["inputs"][name] = entry
    most = max(swings, key=swings.get) if swings else None
    out["moves_governing_margin_most"] = most
    out["statement"] = (
        "no varied case was evaluated" if most is None else
        f"{most} moves the governing margin most: a {step:.0%} change moves it by "
        f"{swings[most]:.4f} from {base:.4f}; "
        + ", ".join(f"{n} {v:.4f}" for n, v in swings.items() if n != most)
    )
    return out


def platform_screen(inputs: Mapping, *, with_sensitivity: bool = True) -> dict:
    """Run the four engines in order and give one table with the governing check."""
    validate(inputs)
    cache: dict = {}
    result = _run(inputs, cache)
    overall, governing = _overall(result["table"])
    result.update({
        "overall_verdict": overall,
        "governing_check": None if governing is None else governing["check"],
        "governing_utilisation": None if governing is None else governing["utilisation"],
        "not_evaluated": [{"check": r["check"], "reason": r["reason"]}
                          for r in result["table"] if r["verdict"] == NOT_EVALUATED],
        "method": dict(METHOD),
    })
    if with_sensitivity:
        result["sensitivity"] = sensitivity(inputs, result["table"], mooring_cache=cache)
    return result


# -- registry workflow ------------------------------------------------------------------------
def router(cfg: dict) -> dict:
    settings = dict(cfg.get("platform_screen") or {})
    output_cfg = settings.pop("outputs", {}) or {}
    case = settings.pop("case", None)
    result = platform_screen(settings)
    payload = {**({"case": case} if case else {}), "inputs": settings, "result": result,
               "screening_status": result["overall_verdict"]}
    directory = Path(output_cfg.get("directory", "results/platform_screen"))
    if not directory.is_absolute():
        directory = Path(cfg.get("_config_dir_path", Path.cwd())) / directory
    directory.mkdir(parents=True, exist_ok=True)
    path = directory / output_cfg.get("summary_json", "platform_screen_summary.json")
    path.write_text(json.dumps(payload, indent=2, default=str), encoding="utf-8")
    payload["summary_json"] = str(path)
    cfg["platform_screen"] = payload
    cfg["screening_status"] = result["overall_verdict"]
    return cfg
