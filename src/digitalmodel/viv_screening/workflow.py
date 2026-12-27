"""Current-envelope lock-in screening with annual cross-flow and in-line damage."""

import csv
import math
from pathlib import Path

import pandas as pd
import yaml

from digitalmodel.fatigue.c203_editions import (
    DNV_RP_C203_IMPLEMENTED_EDITION,
    DNV_RP_C203_VERIFIED_EDITION,
    c203_sn_table,
)
from digitalmodel.fatigue.damage import miner_damage
from digitalmodel.fatigue.sn_curves import get_sn_curve
from digitalmodel.orcaflex.viv_screening import estimate_response_amplitude
from digitalmodel.viv_screening.inputs import parse_in_line, parse_inputs
from digitalmodel.viv_lock_in_bands import (
    CF_LOCK_IN_VR_LOW_MASS_RATIO,
    IL_LOCK_IN_KS_MAX,
    IL_LOCK_IN_VR,
)
from digitalmodel.common.limits import within_limit

REPO_ROOT = Path(__file__).resolve().parents[3]
SECONDS_PER_YEAR = 365.25 * 24.0 * 3600.0
DETAILED_TOOL = "SHEAR7/VIVANA-class detailed VIV analysis"
CF_LOCK_IN_VR = CF_LOCK_IN_VR_LOW_MASS_RATIO  # C205 (2010) Sec. 9.1.7, risers and pipelines
DAMAGE_COLUMNS = (
    "stress_range_MPa",
    "cycles_per_year",
    "damage_per_year",
    "il_stress_range_MPa",
    "il_cycles_per_year",
    "il_damage_per_year",
)
STANDARD = (
    "DNV-RP-C205 (October 2010) Sec 9.1.7 and 9.1.8 reduced-velocity screening; "
    "DNV-RP-F105 (2017) Sec 4 natural frequency; "
    "DNV-RP-C203 S-N Miner damage rate (table numbering: "
    f"{DNV_RP_C203_IMPLEMENTED_EDITION}; verified coefficients: "
    f"{DNV_RP_C203_VERIFIED_EDITION}; edition equivalence unresolved)"
)


def router(cfg: dict) -> dict:
    settings, beam, viv = parse_inputs(cfg)
    in_line = parse_in_line(settings, viv)
    from digitalmodel.viv_screening import long_riser  # #4868; imported here to keep line locators

    long_block = long_riser.parse(settings, beam, viv)
    if long_block is not None and in_line is not None:
        raise ValueError(
            "viv_screening long_riser does not combine with in_line (the DNV-RP-F105 "
            "in-line model is for free spans)"
        )
    rows = _mode_rows(settings, beam, viv, in_line)
    reasons = _escalation_reasons(settings, rows, viv, in_line, long_block is not None)
    curve_settings = settings["sn_curve"]
    try:
        curve = get_sn_curve(curve_settings["curve"], curve_settings["environment"])
    except ValueError as exc:
        raise ValueError(f"viv_screening sn_curve: {exc}") from exc
    cf_rate = il_rate = None
    long_result = None
    if long_block is not None and not reasons:
        long_result, cf_rate = _long_riser_rate(rows, settings, beam, viv, long_block, curve, reasons)
    elif not reasons:
        cf_rate = _damage_rate(rows, settings, curve)
        if in_line is not None:
            il_rate = _in_line_damage_rate(rows, settings, curve, in_line)
    # The life is the minimum of the in-line and cross-flow lives
    # (DNV-RP-F105, 2.4.8), so the larger of the two rates governs.
    rate = cf_rate if il_rate is None else max(cf_rate, il_rate)
    life = None if rate is None else (1 / rate if rate > 0 else math.inf)
    required_life = settings["design_life_years"] * settings["dff"]
    locked = [row["mode"] for row in rows if row["cf_lock_in"] or row["il_lock_in"]]
    # A FAIL stands: a response that is not modelled can only add damage to it.
    # Otherwise the screen escalates instead of passing (#3283 V01).
    if not reasons and not (locked and not within_limit(required_life, life)):
        reasons.extend(_unmodelled_response(rows, in_line))
        if reasons:
            rate = life = cf_rate = il_rate = None
            for row in rows:
                row.update({key: None for key in row if key in DAMAGE_COLUMNS})
    status = (
        "escalate"
        if reasons
        else ("fail" if locked and not within_limit(required_life, life) else "pass")
    )
    totals = {
        "screening_status": status,
        "modes_checked": len(rows),
        "lock_in_count": len(locked),
        "cf_lock_in_count": sum(row["cf_lock_in"] for row in rows),
        "il_lock_in_count": sum(row["il_lock_in"] for row in rows),
        "il_lock_in_unassessed": in_line is None
        and any(row["il_lock_in"] for row in rows),
        "screening_damage_rate_per_year": rate,
        "screening_life_years": life,
        "required_life_years": required_life,
        "dff_margin": None if life is None else life / required_life,
    }
    if in_line is not None:
        totals["cf_damage_rate_per_year"] = cf_rate
        totals["il_damage_rate_per_year"] = il_rate
    cfg["viv_screening"] = _result_block(
        settings, rows, viv, locked, totals, reasons, in_line
    )
    if long_result is not None:
        # The input block stays as given, so a returned or echoed configuration runs again.
        cfg["viv_screening"]["long_riser_result"] = long_result
    if in_line is not None:
        cfg["viv_screening"]["in_line_response"] = in_line.echo()
    _write_outputs(cfg, settings, rows, totals)
    return cfg


def _intersection(
    low: float, high: float, lower: float, upper: float, peak: float
) -> float | None:
    lo, hi = max(low, lower), min(high, upper)
    if lo > hi:
        return None
    return min(hi, max(lo, peak))


def _unmodelled_response(rows: list[dict], in_line) -> list[str]:
    """Reasons why a result without a failure cannot be a pass."""
    if in_line is None:
        reasons = []
        if any(row["il_lock_in"] for row in rows):
            reasons.append(
                "T6: in-line lock-in present; in-line fatigue is not assessed by "
                "this screening, so cross-flow damage alone cannot pass it. "
                "Declare in_line.safety_class and in_line.span_type to assess it "
                "by DNV-RP-F105 Sec. 4.3"
            )
        return reasons
    if any(in_line.cross_flow_possible(row["Vr_lo"], row["Vr_hi"]) for row in rows):
        return [
            "T9: the design reduced velocity of a mode is between 2 and 16, where "
            "DNV-RP-F105 Figure 4-5 gives a cross-flow response. That response and the "
            "in-line motion it induces (4.2.2) are not assessed by this screening"
        ]
    return []


def _mode_rows(settings: dict, beam, viv, in_line=None) -> list[dict]:
    envelope = settings["current_envelope_m_s"]
    il_band = IL_LOCK_IN_VR if in_line is None else in_line.band
    rows = []
    for mode in range(1, settings["n_modes"] + 1):
        frequency = beam.natural_frequency(mode)
        if not math.isfinite(frequency) or frequency <= 0:
            raise ValueError(
                "viv_screening natural frequency must be finite and positive"
            )
        low = envelope["minimum"] / (frequency * viv.outer_diameter)
        high = envelope["maximum"] / (frequency * viv.outer_diameter)
        cf = _intersection(low, high, *CF_LOCK_IN_VR, 6.0)
        il = _intersection(low, high, *il_band, 2.25)
        # DNV-RP-C205 (October 2010) Sec. 9.6.3.2: the steady-current in-line band
        # applies only for Ks <= 1.8 (#5718). A declared in_line block uses its own band.
        if in_line is None and viv.stability_parameter > IL_LOCK_IN_KS_MAX:
            il = None
        # Full precision: rounding A/D here zeroed near-boundary damage (#3283 V03).
        amplitude = (
            estimate_response_amplitude(
                cf, viv.outer_diameter, viv.stability_parameter, decimals=None
            )
            if cf is not None
            else 0.0
        )
        rows.append(
            {
                "mode": mode,
                "f_n_Hz": frequency,
                "Vr_lo": low,
                "Vr_hi": high,
                "governing_Vr": cf if cf is not None else il,
                "reynolds": viv.reynolds_number,
                "strouhal": viv.st,
                "Ks": viv.stability_parameter,
                "cf_lock_in": cf is not None,
                "il_lock_in": il is not None,
                "A_over_D": amplitude,
                "stress_range_MPa": None,
                "cycles_per_year": None,
                "damage_per_year": None,
            }
        )
        if in_line is not None:
            rows[-1].update(
                il_A_over_D=in_line.maximum_amplitude(low, high),
                il_stress_range_MPa=None,
                il_cycles_per_year=None,
                il_damage_per_year=None,
            )
    return rows


def _long_riser_rate(rows, settings, beam, viv, block, curve, reasons):
    """Damage rate of the dominant mode on the long-riser path; adds T7 or T10 to ``reasons``.

    T1, T2 and T3 do not apply on this path (#4868): the unit modal stress is computed for each
    mode, and the multi-mode response is stated as a caveat instead of escalating.
    """
    from digitalmodel.viv_screening import long_riser
    for row in rows:
        row.update(stress_range_MPa=0.0, cycles_per_year=0.0, damage_per_year=0.0)

    def damage_of(stress_range, row):
        return _annual_damage(stress_range, _annual_cycles(row, settings), curve)

    result = long_riser.assess(rows, settings, beam, viv, block, damage_of)
    dominant = result.pop("dominant_row")
    if dominant is not None:
        if result["verdict"] == "indeterminate":
            reasons.append(
                f"T7: the dominant long-riser mode {dominant['mode']} is locked in with zero "
                "modelled A/D; response is indeterminate"
            )
            return result, None
        dominant.update(
            stress_range_MPa=result["stress_range_MPa"],
            cycles_per_year=_annual_cycles(dominant, settings),
            damage_per_year=result["damage_rate_per_year"],
        )
    if result["verdict"] == "escalate":
        reasons.append(
            f"T10: long-riser dominant mode {result['dominant_mode']} uses "
            f"{result['damage_share_of_allowable']:.3g} of the allowable damage, more than "
            f"{long_riser.DAMAGE_SHARE_LIMIT:g}; the multi-mode response is not modelled"
        )
    return result, result["damage_rate_per_year"]


def _escalation_reasons(
    settings: dict, rows: list[dict], viv, in_line=None, long_path: bool = False
) -> list[str]:
    if not rows:
        raise ValueError("viv_screening rows must be nonempty for modal coverage")
    last_vr = rows[-1]["Vr_hi"]
    if not math.isfinite(last_vr) or last_vr < 0:
        raise ValueError("viv_screening Vr_hi must be finite and nonnegative")
    locked = [row for row in rows if row["cf_lock_in"] or row["il_lock_in"]]
    reasons = []
    # On the long-riser path the unit modal stress is computed for each mode and the
    # multi-mode response is a stated caveat, so T1, T2 and T3 do not apply (#4868).
    if not long_path and locked and settings["unit_modal_stress_MPa"] is None:
        reasons.append("T1: lock-in requires unit_modal_stress_MPa")
    if not long_path and any(row["cf_lock_in"] and row["A_over_D"] > 0.8 for row in rows):
        reasons.append("T2: cross-flow A/D exceeds 0.8 screening confidence limit")
    if not long_path and len(locked) >= 3:
        reasons.append("T3: three or more unique modes locked in (CF and IL combined)")
    # Vr_hi = U_max/(f_n*D) decreases with increasing modal frequency.
    # Strictly below both inclusive bands is required to clear higher modes.
    il_lower = IL_LOCK_IN_VR[0] if in_line is None else in_line.band[0]
    if last_vr >= min(CF_LOCK_IN_VR[0], il_lower):
        reasons.append(
            "T4: modal coverage incomplete; last checked Vr_hi has not "
            "fallen below both CF and IL lock-in bands"
        )
    if not 300 <= viv.reynolds_number <= 1e7:
        reasons.append(
            "T5: Reynolds number outside workflow applicability window [300, 1e7]"
        )
    # Inclusive lock-in at a band edge has zero modelled A/D; that is an
    # indeterminate response, not zero fatigue (#3283 V02). On the long-riser path only
    # the dominant mode's damage is used, so the rule applies to that mode alone.
    if not long_path and any(row["cf_lock_in"] and not row["A_over_D"] > 0 for row in rows):
        reasons.append(
            "T7: cross-flow lock-in with zero modelled A/D (reduced velocity outside 4 to 8, "
            "which the response curve covers, or suppressed response); response is indeterminate"
        )
    return reasons


def _annual_cycles(row: dict, settings: dict) -> float:
    return row["f_n_Hz"] * settings["exposure_fraction"] * SECONDS_PER_YEAR


def _annual_damage(stress: float, cycles: float, curve) -> float:
    if stress == 0:
        return 0.0
    histogram = pd.DataFrame([{"stress_range": stress, "cycles": cycles}])
    damage = miner_damage(histogram, curve).attrs["total_damage"]
    if not math.isfinite(damage) or damage < 0:
        raise ValueError("viv_screening annual damage must be finite and nonnegative")
    return damage


def _damage_rate(rows: list[dict], settings: dict, curve) -> float:
    total = 0.0
    for row in rows:
        row.update(stress_range_MPa=0.0, cycles_per_year=0.0, damage_per_year=0.0)
        if not row["cf_lock_in"]:
            continue
        stress = 2 * settings["unit_modal_stress_MPa"] * row["A_over_D"]
        cycles = _annual_cycles(row, settings)
        damage = _annual_damage(stress, cycles, curve)
        row.update(stress_range_MPa=stress, cycles_per_year=cycles, damage_per_year=damage)
        total += damage
    return total


def _in_line_damage_rate(rows: list[dict], settings: dict, curve, in_line) -> float:
    """In-line damage per year, DNV-RP-F105 4.3.3, cycling at f_n (4.2.3).

    Every responding mode keeps its full single-mode amplitude. The reduction of
    Appendix A for several modes is not taken.
    """
    total = 0.0
    for row in rows:
        row.update(il_stress_range_MPa=0.0, il_cycles_per_year=0.0, il_damage_per_year=0.0)
        if row["il_A_over_D"] == 0:
            continue
        stress = in_line.stress_range(settings["unit_modal_stress_MPa"], row["il_A_over_D"])
        cycles = _annual_cycles(row, settings)
        damage = _annual_damage(stress, cycles, curve)
        row.update(
            il_stress_range_MPa=stress, il_cycles_per_year=cycles, il_damage_per_year=damage
        )
        total += damage
    return total


def _result_block(settings, rows, viv, locked, totals, reasons, in_line=None) -> dict:
    critical = next((row for row in rows if row["cf_lock_in"]), None)
    return {
        **settings,
        **totals,
        "lock_in_modes": locked,
        "critical_mode": critical["mode"] if critical else None,
        "critical_vr": critical["governing_Vr"] if critical else None,
        "stability_parameter_Ks": viv.stability_parameter,
        "mode_flags": [
            {key: row[key] for key in ("mode", "cf_lock_in", "il_lock_in")}
            for row in rows
        ],
        "escalation": {
            "required": bool(reasons),
            "reason": "; ".join(reasons) if reasons else None,
            "recommended_tool": DETAILED_TOOL,
        },
        "standard": STANDARD,
        "provenance": _provenance(settings["sn_curve"], in_line),
    }


def _provenance(curve_settings: dict, in_line=None) -> dict:
    # The router has validated this selection with get_sn_curve before use.
    environment = curve_settings["environment"]
    result = {
        "method": "Reduced-velocity lock-in screening (Vr envelope over current profile) "
        "+ narrow-band Miner damage-rate estimate",
        "code_editions": [
            "DNV-RP-C205:2010-10 (Sec. 9.1.7 lock-in band, Sec. 9.1.8 stability parameter)",
            "DNV-RP-C205:2019 (amplitude curve; edition not held, not verified)",
            "DNV-RP-F105:2017",
            f"DNV-RP-C203:{DNV_RP_C203_IMPLEMENTED_EDITION} (table numbering)",
            f"DNV-RP-C203:{DNV_RP_C203_VERIFIED_EDITION} (verified coefficients)",
        ],
        "c203": {
            "table_numbering_edition": DNV_RP_C203_IMPLEMENTED_EDITION,
            "coefficients_verified_edition": DNV_RP_C203_VERIFIED_EDITION,
            "edition_equivalence": "unresolved",
            "curve": curve_settings["curve"].upper(),
            "environment": environment,
            "table": c203_sn_table(environment, DNV_RP_C203_IMPLEMENTED_EDITION),
            "verified_values_table": c203_sn_table(
                environment, DNV_RP_C203_VERIFIED_EDITION
            ),
        },
        "assumptions": [
            "single-structure uniform beam modes",
            "A/D from RP-C205 Fig 9-3 simplified curve",
            "user-supplied unit modal stress at A/D=1",
            "envelope (not sheared) current screening",
        ],
        "units": {"stress": "MPa", "frequency": "Hz", "speed": "m/s"},
        "validated_path": "screening",
        "limitations": [
            "cross-flow damage only; in-line lock-in escalates (T6)",
            "synthetic analytic golden; corpus validation deferred",
        ],
        "applicability_basis": "Escalation thresholds and Reynolds window from workflow plan",
    }
    if in_line is not None:
        result["in_line"] = {
            "method": in_line.echo()["standard"],
            "clauses": {
                "stability parameter": "4.1.8",
                "response coordinates": "4.3.5",
                "flow reduction factors": "4.3.6",
                "stress range": "4.3.3",
                "governing life": "2.4.8",
                "safety factors": "Tables 2-2 and 2-3",
            },
            "assumptions": [
                "steady current, psi_alpha,IL = 1 (4.3.7)",
                "in-line and cross-flow share the beam frequencies and unit modal stress",
                "damping_ratio is the total modal damping; hydrodynamic damping is zero",
            ],
        }
        result["limitations"][0] = (
            "cross-flow response for design reduced velocities of 2 to 16 is not "
            "assessed to DNV-RP-F105; such a case cannot pass (T9)"
        )
    return result


def _write_outputs(cfg: dict, settings: dict, rows: list[dict], totals: dict) -> None:
    directory = _output_dir(cfg, settings)
    stem = _input_stem(cfg)
    results = directory / f"{stem}_viv_screening.csv"
    summary = directory / f"{stem}_viv_screening_summary.csv"
    _write_csv(results, rows)
    _write_csv(summary, [totals])
    cfg["viv_screening"].update(
        results_csv=_display_path(results), summary_csv=_display_path(summary)
    )


def _output_dir(cfg: dict, settings: dict) -> Path:
    value = settings.get("output_dir", "results")
    if not isinstance(value, str) or not value.strip():
        raise ValueError("viv_screening output_dir must be a nonempty path string")
    output_dir = Path(value)
    if not output_dir.is_absolute():
        output_dir = _config_dir(cfg) / output_dir
    return output_dir


def _config_dir(cfg: dict) -> Path:
    if cfg.get("_config_dir_path"):
        return Path(cfg["_config_dir_path"])
    if cfg.get("_config_file_path"):
        return Path(cfg["_config_file_path"]).parent
    return Path.cwd()


def _input_stem(cfg: dict) -> str:
    if cfg.get("_config_file_path"):
        return Path(cfg["_config_file_path"]).stem
    return str(cfg.get("basename", "viv_screening"))


def _write_csv(path: Path, rows: list[dict]) -> None:
    if not rows:
        raise ValueError("viv_screening cannot write empty results")
    path.parent.mkdir(parents=True, exist_ok=True)
    with path.open("w", newline="", encoding="utf-8") as stream:
        writer = csv.DictWriter(stream, fieldnames=list(rows[0]), lineterminator="\n")
        writer.writeheader()
        for row in rows:
            writer.writerow(
                {
                    key: format(value, ".12g") if isinstance(value, float) else value
                    for key, value in row.items()
                }
            )


def _display_path(path: Path) -> str:
    resolved = path.resolve()
    try:
        return resolved.relative_to(REPO_ROOT.resolve()).as_posix()
    except ValueError:
        return str(resolved)


def save_echo(cfg: dict) -> None:
    """Write the workflow echo without shared runtime paths and timestamps."""
    result = cfg["viv_screening"].copy()
    config_dir = _config_dir(cfg).resolve()
    for key in ("results_csv", "summary_csv"):
        path = Path(result[key])
        if not path.is_absolute():
            path = REPO_ROOT / path
        try:
            result[key] = path.resolve().relative_to(config_dir).as_posix()
        except ValueError:
            result[key] = path.name
    echo = {
        "basename": "viv_screening",
        "default": cfg["default"],
        "viv_screening": result,
    }
    path = _output_dir(cfg, cfg["viv_screening"]) / f"{_input_stem(cfg)}.yml"
    path.parent.mkdir(parents=True, exist_ok=True)
    text = yaml.safe_dump(echo, sort_keys=False)
    source = cfg.get("_config_file_path")
    if source and path.exists() and Path(source).exists() and path.samefile(source):
        # The echo would replace its own input. Write a fallback name with
        # exclusive creation so no existing file (an independent
        # <stem>_echo.yml or a hard link to the input) is ever replaced.
        stem = path.stem
        for index in range(1, 1000):
            suffix = "_echo" if index == 1 else f"_echo_{index}"
            candidate = path.with_name(f"{stem}{suffix}.yml")
            try:
                with candidate.open("x", encoding="utf-8") as stream:
                    stream.write(text)
                return
            except FileExistsError:
                continue
        raise ValueError(f"viv_screening echo: no free name beside {path.name}")
    path.write_text(text, encoding="utf-8")
