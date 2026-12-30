"""DTMB 5415 model-scale CT screen against selected INSEAN 2340 runs.

Holtrop and Mennen (1982), pp. 166-168, with the repository's Fn limit
from Holtrop (1984) §2. See docs/examples/dtmb5415-tank.md for hand checks.
The nominal area and the tank conditions are provisional. The two public
sources and exact run locators are recorded in dtmb5415/sources.yml.
"""

import math
from itertools import groupby
from statistics import fmean

from digitalmodel.common import validate
from digitalmodel.naval_architecture import dtmb5415_particulars as dp
from digitalmodel.naval_architecture import holtrop_mennen as hm
from digitalmodel.naval_architecture.holtrop_coefficients import G, RHO_SW
from digitalmodel.naval_architecture.resistance import ittc_1957_cf


def _model_hull() -> tuple[dict, float, float]:
    model = dp.condition("insean_pmm_bare")
    res = dp.integrated_results()["results"]
    length = validate.positive("lwl_m", model["lwl_m"])
    beam = validate.positive("bwl_m", model["bwl_m"])
    draft = validate.positive("t_m", model["t_m"])
    volume = validate.positive("displacement_m3", model["displacement_m3"])
    cb = volume / (length * beam * draft)
    cm = validate.in_range("cm", model["cm"], 0, 1, low_inclusive=False)
    # IGES x increases aft from FP. H82 uses forward from mid-waterline.
    x_aft = validate.finite("lcb_x_m", res["lcb_x_m"]["value"]) - validate.finite(
        "waterline_x_fwd_m", res["waterline_x_fwd_m"]["value"]
    )
    if validate.non_negative("abt_m2", res["abt_m2_at_stem"]["value"]) != 0:
        raise ValueError("nonzero ABT requires a sourced bulb centre and resistance")
    hull = {
        "lwl": length,
        "beam": beam,
        "draft": draft,
        "tf": draft,
        "cb": cb,
        "cm": cm,
        "cp": cb / cm,
        "cwp": validate.positive("cwp", res["cwp_on_stated_lwl_bwl"]["value"]),
        "lcb_pct": 100 * (0.5 - x_aft / length),
        "at": validate.non_negative("at_m2", res["at_m2"]["value"]),
        "abt": 0.0,
        "hb": 0.0,  # hB unused when the section is empty
    }
    wetted = validate.positive("wetted_surface_m2", res["wetted_surface_m2"]["value"])
    return hull, validate.positive("lpp_m", model["lpp_m"]), wetted


def _tank_points(runs: list[dict], lines: list[int]):
    """Average repeats only at equal Fn and Re. Refuse incomplete series."""
    if not runs or [r["line"] for r in runs] != lines:
        raise ValueError("tank runs do not match the cited CSV lines")
    for fn, group in groupby(runs, key=lambda r: r["froude"]):
        rows = list(group)
        re = validate.positive("reynolds", rows[0]["reynolds"])
        for row in rows:
            validate.in_range("froude", row["froude"], 0.1, 0.41)
            validate.in_range("ct", row["ct"], 0, 1, low_inclusive=False)
            # Both columns have three significant figures in the public CSV.
            cf = validate.positive("cf", row["cf"])
            if row["reynolds"] != re or abs(ittc_1957_cf(re) - cf) > 6e-6:
                raise ValueError("inconsistent Reynolds number or CF in tank runs")
        yield fn, re, fmean(r["ct"] for r in rows), len(rows)


def dtmb5415_tank_comparison(*, cstern: float) -> dict:
    """Signed CT differences for an assumed H82 Cstern in [-10, 10].

    Requires the repository fixtures. No acceptance criterion is inferred.
    Fn is on Lpp in the transcription (assumed) and Lwl in the regression.
    """
    try:
        cstern = validate.in_range("cstern", cstern, *hm.CSTERN_RANGE)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc

    sources, runs = dp.tank_records()
    s0 = validate.positive("nominal_area_m2", sources["area"]["nominal_area_m2"])
    hull, lpp, wetted = _model_hull()
    length, beam, draft = hull["lwl"], hull["beam"], hull["draft"]
    flags = hm.range_flags(length, beam, draft, hull["cp"], cstern)
    if flags:
        raise ValueError(", ".join(flags))
    form = hm.form_factor_k1(length, beam, draft, hull["cp"], hull["lcb_pct"], cstern)
    points = []
    for fn, re, ct, count in _tank_points(runs, sources["tank"]["lines"]):
        speed = fn * math.sqrt(G * lpp)
        fn_lwl = speed / math.sqrt(G * length)
        point = {
            "froude_lpp": fn,
            "froude_lwl": fn_lwl,
            "speed_m_s": speed,
            "ct_efd": ct,
            "runs": count,
            "reynolds_lpp": re,
        }
        points.append(point)
        if fn_lwl > hm.FN_MAX_WAVE:
            point.update(
                status="not evaluated",
                ct_holtrop=None,
                percent_difference=None,
                reason=f"Fn on Lwl exceeds {hm.FN_MAX_WAVE} (Holtrop 1984 §2)",
            )
            continue

        # The engine density cancels in RW/(q S0) and RTR/(q S0).
        # Bare model, no appendages or model-ship allowance. ABT=0 gives RB=0.
        q_s0 = 0.5 * RHO_SW * speed**2 * s0
        cf = ittc_1957_cf(re * length / lpp)
        viscous = form * cf * wetted / s0
        wave = hm.wave_resistance(**hull, speed_ms=speed, cstern=cstern) / q_s0
        transom = (
            hm.transom_resistance(speed, hull["at"], beam, hull["cwp"], length) / q_s0
        )
        prediction = validate.positive("ct_holtrop", viscous + wave + transom)
        point.update(
            status="provisional",
            cf_ittc57=cf,
            ct_viscous=viscous,
            ct_wave=wave,
            ct_transom=transom,
            ct_holtrop=prediction,
            percent_difference=validate.finite(
                "percent_difference", 100 * (prediction - ct) / ct
            ),
        )

    return {
        "status": "provisional",
        "notice": "Screening result. Verify with a qualified engineer before use.",
        "primary_readback": sources["tank"]["primary_readback"],
        "assumptions": [
            "SIMMAN INSEAN bare geometry at even keel assumed for the 2340 tests",
            "Fn and Re assumed on Lpp",
            f"S0 = {s0} m² " + sources["area"]["qualification"],
            f"Cstern = {cstern:g} assumed, hull-specific value not established",
        ],
        "references": sources,
        "cstern": cstern,
        "lcb_percent_lwl_forward": hull["lcb_pct"],
        "form_factor_1_plus_k1": form,
        "wetted_surface_m2": wetted,
        "nominal_area_m2": s0,
        "points": points,
    }
