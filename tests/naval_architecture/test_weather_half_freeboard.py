# ABOUTME: 46 CFR 170.170 weather criterion takes T at half-freeboard immersion
# ABOUTME: (issue #6054), not the deck-edge angle used by the lifting check.
"""46 CFR 170.170(a): T is the lesser of 14 deg and the heel at which one half
of the freeboard to the deck edge is immersed (eCFR; same in the 2011 GPO
edition). Box barge L 80 m, B 16 m, draft 4 m, depth 7 m (freeboard 3 m),
W 5248 t, ocean service: P = 0.055 + (80/1309)^2 t/m2, A 400 m2, H 6 m.
Wall-sided: deck edge atan(3/8) = 20.556 deg, half freeboard atan(1.5/8) =
10.620 deg, so GM_req = P A H / (W tan 10.620) = 0.1432563 m.
"""

import copy
import math

import numpy as np
import pytest

from digitalmodel.naval_architecture.vessel_stability_screening import (
    Citation,
    WeatherCriterion,
    max_kg_screening,
    weather_criterion_cfr_170_170,
)
from digitalmodel.vessel_stability_screening.workflow import router

P = 0.055 + (80.0 / 1309.0) ** 2
W = 5248.0
DECK_EDGE = math.degrees(math.atan(3.0 / 8.0))
HALF_FREEBOARD = math.degrees(math.atan(1.5 / 8.0))
GM_REQ = 0.14325630889086846  # P A H / (W x 0.1875)
GM_REQ_14 = 0.1077318  # the old, non-conservative T = 14 deg value
CITE = Citation("46 CFR 170.170", "eCFR 2026", "170.170(a)")
WEATHER = WeatherCriterion(P, 400.0, 6.0, CITE)
HEELS = [0.0, 5.0, 10.0, 15.0, 20.0, 25.0, 30.0, 35.0, 40.0]
# KN to 20 deg is wall-sided (deck edge immerses at 20.56 deg). The 25-40 deg
# entries are synthetic, not the immersed-rectangle values in KN_RECTANGLE
# (checked by test_kn_rectangle_reference); they do not control this
# weather-only limit.
KN = [0.0, 0.6409210821756783, 1.2878171187252472, 1.9475593211025874,
      2.6289714239169686, 3.3442547506601583, 4.0, 4.5, 4.9]
KM = 7.333333333333333
# Immersed 16 x 7 m rectangle, section area 64 m2, at 25/30/35/40 deg.
KN_RECTANGLE = {25.0: 3.263555518, 30.0: 3.752281019, 35.0: 4.077103357,
                40.0: 4.291110884}

SETTINGS = {
    "vessel": {"name": "box barge", "lbp_m": 80.0,
               "deck_edge_immersion_deg": DECK_EDGE,
               "half_freeboard_immersion_deg": HALF_FREEBOARD,
               "downflooding_angle_deg": 40.0},
    "hydrostatics": {"table": [
        {"draft_m": t, "displacement_t": 1312.0 * t,
         "km_m": t / 2.0 + 256.0 / (12.0 * t), "lcb_m": 40.0, "lcf_m": 40.0,
         "mct_t_m_per_cm": 87.46666667, "tpc_t_per_cm": 13.12}
        for t in (2.0, 3.0, 4.0, 5.0)]},
    "loading_condition": {"name": "departure", "items": [
        {"name": "lightship", "weight_t": 3000.0, "vcg_m": 5.0, "lcg_m": 40.0,
         "contents": "solid"},
        {"name": "cargo", "weight_t": 2248.0, "vcg_m": 6.0, "lcg_m": 40.0,
         "contents": "solid"}]},
    "criteria": {
        "imo_intact": {"enabled": False, "reason": "weather case only"},
        "weather_cfr_170_170": {
            "wind_pressure_t_m2": P, "windage_area_m2": 400.0,
            "windage_lever_m": 6.0, "max_heel_deg": 14.0,
            "citation": {"standard": "46 CFR 170.170", "edition": "eCFR 2026",
                         "clause": "170.170(a)"}}},
}


def _run(tmp_path, vessel_update=None, drop=()):
    settings = copy.deepcopy(SETTINGS)
    settings["vessel"].update(vessel_update or {})
    for key in drop:
        del settings["vessel"][key]
    settings["output_dir"] = str(tmp_path / "results")
    cfg = {"basename": "vessel_stability_screening",
           "vessel_stability_screening": settings,
           "_config_dir_path": str(tmp_path)}
    return router(cfg)["vessel_stability_screening"]


def _weather_row(result):
    return next(c for c in result["criteria_results"]
                if c["key"] == "cfr_170_170_weather_gm")


def test_half_freeboard_angle_sets_t_below_14_deg():
    result = weather_criterion_cfr_170_170(
        WEATHER, W, 2.0, half_freeboard_immersion_deg=HALF_FREEBOARD
    )
    assert result.required == pytest.approx(GM_REQ, rel=1e-9)


def test_workflow_uses_half_freeboard_not_deck_edge(tmp_path):
    row = _weather_row(_run(tmp_path))
    assert row["required"] == pytest.approx(GM_REQ, rel=1e-9)
    assert row["required"] != pytest.approx(GM_REQ_14, rel=1e-3)


def test_workflow_missing_half_freeboard_is_an_open_item(tmp_path):
    result = _run(tmp_path, drop=("half_freeboard_immersion_deg",))
    assert any("half_freeboard_immersion_deg" in item
               for item in result["status_reasons"])


def test_workflow_half_freeboard_not_limiting_needs_reason(tmp_path):
    # Declared override: the real geometry immerses half the freeboard at
    # 10.62 deg; this test only checks that a written reason is honoured.
    result = _run(
        tmp_path,
        {"half_freeboard_not_limiting": "half freeboard immerses beyond 14 deg"},
        drop=("half_freeboard_immersion_deg",),
    )
    assert not any("half_freeboard" in item for item in result["status_reasons"])
    assert _weather_row(result)["required"] == pytest.approx(GM_REQ_14, rel=1e-6)


@pytest.mark.parametrize("angle", [float("nan"), 0.0, -5.0, float("inf")])
def test_unusable_half_freeboard_angle_rejected(angle):
    with pytest.raises(ValueError, match="half_freeboard_immersion_deg"):
        weather_criterion_cfr_170_170(
            WEATHER, W, 2.0, half_freeboard_immersion_deg=angle
        )


@pytest.mark.parametrize("cast", [np.int32, np.int64, np.float32, np.float64])
def test_numpy_angle_types_accepted(cast):
    result = weather_criterion_cfr_170_170(
        WEATHER, W, 2.0, half_freeboard_immersion_deg=cast(10)
    )
    expected = P * 400.0 * 6.0 / (W * math.tan(math.radians(10.0)))
    assert result.required == pytest.approx(expected, rel=1e-6)


def test_max_kg_weather_limit_uses_half_freeboard_angle():
    limits = max_kg_screening(
        HEELS, KN, KM, W, weather=WEATHER, include_imo=False,
        deck_edge_immersion_deg=DECK_EDGE,
        half_freeboard_immersion_deg=HALF_FREEBOARD,
    )
    weather = next(lim for lim in limits if lim.key == "cfr_170_170_weather_gm")
    assert weather.kg_limit_m == pytest.approx(KM - GM_REQ, abs=2e-4)


# -- round 2: no silent change for legacy callers ------------------------------


def test_legacy_positional_fourth_argument_is_rejected():
    # The fourth slot was the deck-edge angle; binding it to the new meaning
    # gave passed=True at 14 deg with GM 0.12 m (needed 0.14326 m at 10.62).
    with pytest.raises(TypeError):
        weather_criterion_cfr_170_170(WEATHER, W, 0.12, DECK_EDGE)
    result = weather_criterion_cfr_170_170(
        WEATHER, W, 0.12, half_freeboard_immersion_deg=HALF_FREEBOARD
    )
    assert not result.passed
    assert result.required == pytest.approx(GM_REQ, rel=1e-9)


# Freeboard 1.5 m on the 16 m beam: deck edge atan(1.5/8) = 10.620 deg,
# half freeboard atan(0.75/8) = 5.356 deg. Base took T = deck edge
# (KG limit 7.190077 m); a silent 14 deg default would give 7.225602 m.
LOW_DECK = math.degrees(math.atan(1.5 / 8.0))
LOW_HALF = math.degrees(math.atan(0.75 / 8.0))


def test_max_kg_weather_without_half_freeboard_is_rejected():
    with pytest.raises(ValueError, match="half_freeboard_immersion_deg"):
        max_kg_screening(HEELS, KN, KM, W, weather=WEATHER, include_imo=False,
                         deck_edge_immersion_deg=LOW_DECK)
    for blank in ("", "   ", None):
        with pytest.raises(ValueError, match="half_freeboard_not_limiting"):
            max_kg_screening(HEELS, KN, KM, W, weather=WEATHER,
                             include_imo=False, deck_edge_immersion_deg=LOW_DECK,
                             half_freeboard_not_limiting=blank)


def test_max_kg_weather_explicit_half_freeboard_angle():
    limits = max_kg_screening(
        HEELS, KN, KM, W, weather=WEATHER, include_imo=False,
        deck_edge_immersion_deg=LOW_DECK, half_freeboard_immersion_deg=LOW_HALF,
    )
    # KM - PAH/(W x 0.09375) = 7.333333 - 0.286513 = 7.046821 m
    assert limits[0].kg_limit_m == pytest.approx(7.046821, abs=2e-4)


@pytest.mark.parametrize("cast", [np.int32, np.int64, np.float32])
def test_max_kg_half_freeboard_numpy_types(cast):
    limits = max_kg_screening(
        HEELS, KN, KM, W, weather=WEATHER, include_imo=False,
        half_freeboard_immersion_deg=cast(10),
    )
    # GM at T = 10 deg: 140.964208 / (5248 tan 10) = 0.152333794 m
    assert limits[0].kg_limit_m == pytest.approx(KM - 0.152333794, abs=2e-4)


def test_max_kg_weather_with_written_reason_uses_14_deg():
    limits = max_kg_screening(
        HEELS, KN, KM, W, weather=WEATHER, include_imo=False,
        half_freeboard_not_limiting="declared override for the test",
    )
    assert limits[0].kg_limit_m == pytest.approx(KM - GM_REQ_14, abs=2e-4)
    with pytest.raises(ValueError, match="not both"):
        max_kg_screening(HEELS, KN, KM, W, weather=WEATHER, include_imo=False,
                         half_freeboard_immersion_deg=LOW_HALF,
                         half_freeboard_not_limiting="both given")


def test_max_kg_without_weather_needs_no_half_freeboard():
    # Lifting and IMO keep working with the deck edge alone.
    limits = max_kg_screening(HEELS, KN, KM, W, deck_edge_immersion_deg=LOW_DECK)
    assert limits


def _run_max_kg(tmp_path, vessel_update=None, drop=()):
    settings = copy.deepcopy(SETTINGS)
    settings["vessel"].update(vessel_update or {})
    for key in drop:
        del settings["vessel"][key]
    settings["gz"] = {"heel_deg": HEELS, "kn_m": KN}
    settings["max_kg"] = {"enabled": True}
    settings["output_dir"] = str(tmp_path / "results")
    cfg = {"basename": "vessel_stability_screening",
           "vessel_stability_screening": settings,
           "_config_dir_path": str(tmp_path)}
    return router(cfg)["vessel_stability_screening"]


def test_workflow_max_kg_weather_without_half_freeboard_is_rejected(tmp_path):
    with pytest.raises(ValueError, match="half_freeboard_not_limiting"):
        _run_max_kg(tmp_path, drop=("half_freeboard_immersion_deg",))


def test_workflow_max_kg_weather_uses_half_freeboard(tmp_path):
    result = _run_max_kg(tmp_path)
    assert result["governing_kg_limit_m"] == pytest.approx(KM - GM_REQ, abs=2e-4)
    reasoned = _run_max_kg(
        tmp_path, {"half_freeboard_not_limiting": "declared override"},
        drop=("half_freeboard_immersion_deg",))
    assert reasoned["governing_kg_limit_m"] == pytest.approx(KM - GM_REQ_14, abs=2e-4)


def _clip(poly, a, b, c):
    """Keep the part of a polygon with a*x + b*z <= c."""
    out = []
    for i, p in enumerate(poly):
        q = poly[(i + 1) % len(poly)]
        fp, fq = a * p[0] + b * p[1] - c, a * q[0] + b * q[1] - c
        if fp <= 0:
            out.append(p)
        if fp * fq < 0:
            t = fp / (fp - fq)
            out.append((p[0] + t * (q[0] - p[0]), p[1] + t * (q[1] - p[1])))
    return out


def _area_centroid(poly):
    a = cx = cz = 0.0
    for i, (x0, z0) in enumerate(poly):
        x1, z1 = poly[(i + 1) % len(poly)]
        cr = x0 * z1 - x1 * z0
        a, cx, cz = a + cr, cx + (x0 + x1) * cr, cz + (z0 + z1) * cr
    a /= 2.0
    if a == 0.0:  # waterline entirely below the section
        return 0.0, 0.0, 0.0
    return a, cx / (6.0 * a), cz / (6.0 * a)


def _box_kn(deg, beam=16.0, depth=7.0, area=64.0):
    """KN of a box section heeled at constant immersed area (exact clip)."""
    box = [(-beam / 2, 0.0), (beam / 2, 0.0), (beam / 2, depth),
           (-beam / 2, depth)]
    t = math.radians(deg)
    a, b = -math.sin(t), math.cos(t)
    lo, hi = -2.0 * depth - beam, 2.0 * depth + beam
    for _ in range(200):
        c = 0.5 * (lo + hi)
        if _area_centroid(_clip(box, a, b, c))[0] < area:
            lo = c
        else:
            hi = c
    _, xb, zb = _area_centroid(_clip(box, a, b, 0.5 * (lo + hi)))
    return xb * math.cos(t) + zb * math.sin(t)


def test_kn_rectangle_reference():
    # Wall-sided entries up to 20 deg are the true box values.
    for deg, kn in zip(HEELS[:5], KN[:5]):
        assert _box_kn(deg) == pytest.approx(kn, abs=1e-9)
    # Quoted immersed-rectangle values at 25-40 deg (deck and bottom clip).
    for deg, kn in KN_RECTANGLE.items():
        assert _box_kn(deg) == pytest.approx(kn, abs=1e-9)
    # The test array stays synthetic there: it differs from the real box.
    for deg, kn in zip(HEELS[5:], KN[5:]):
        assert abs(kn - KN_RECTANGLE[deg]) > 1e-3


# -- round 4: the half-freeboard input must not contradict the deck edge ------
# Half the freeboard immerses before the deck edge, so T <= deck-edge angle.
# Fluid GM 0.12 m (KG 7.2133 m) fails at the true T = deck 10.62 deg or less
# (required 0.143256 m) but would pass at 14 deg (required 0.107732 m).


def _low_deck_run(tmp_path, vessel_update, max_kg=False):
    run = _run_max_kg if max_kg else _run
    base = {"deck_edge_immersion_deg": DECK_EDGE_LOW_RUN}
    base.update(vessel_update)
    drop = () if "half_freeboard_immersion_deg" in vessel_update else (
        "half_freeboard_immersion_deg",)
    return run(tmp_path, base, drop=drop)


DECK_EDGE_LOW_RUN = HALF_FREEBOARD  # 10.619655 deg: a 1.5 m freeboard deck edge


@pytest.mark.parametrize("max_kg", [False, True])
@pytest.mark.parametrize("update", [
    {"half_freeboard_not_limiting": "claimed beyond 14 deg"},
    {"half_freeboard_immersion_deg": DECK_EDGE},  # angles swapped: 20.556 > 10.62
])
def test_workflow_rejects_half_freeboard_contradicting_deck_edge(
    tmp_path, update, max_kg
):
    with pytest.raises(ValueError, match="deck_edge_immersion_deg"):
        _low_deck_run(tmp_path, update, max_kg=max_kg)


def test_max_kg_rejects_half_freeboard_above_deck_edge():
    with pytest.raises(ValueError, match="exceeds deck_edge_immersion_deg"):
        max_kg_screening(HEELS, KN, KM, W, weather=WEATHER, include_imo=False,
                         deck_edge_immersion_deg=HALF_FREEBOARD,
                         half_freeboard_immersion_deg=DECK_EDGE)
    with pytest.raises(ValueError, match="half_freeboard_not_limiting"):
        max_kg_screening(HEELS, KN, KM, W, weather=WEATHER, include_imo=False,
                         deck_edge_immersion_deg=HALF_FREEBOARD,
                         half_freeboard_not_limiting="claimed beyond 14 deg")


def test_consistent_angles_still_accepted():
    limits = max_kg_screening(
        HEELS, KN, KM, W, weather=WEATHER, include_imo=False,
        deck_edge_immersion_deg=np.float32(11.0),
        half_freeboard_immersion_deg=np.int32(10),
    )
    assert limits[0].kg_limit_m == pytest.approx(KM - 0.152333794, abs=2e-4)
    for deck in (np.int32(15), DECK_EDGE):
        limits = max_kg_screening(
            HEELS, KN, KM, W, weather=WEATHER, include_imo=False,
            deck_edge_immersion_deg=deck, half_freeboard_not_limiting="stated",
        )
        assert limits[0].kg_limit_m == pytest.approx(KM - GM_REQ_14, abs=2e-4)


def test_workflow_low_deck_with_true_half_freeboard(tmp_path):
    # Deck edge 10.62 deg (freeboard 1.5 m) -> half freeboard 5.356 deg:
    # P A H / (W tan 5.355825) = 140.964208 / (5248 x 0.09375) = 0.286513 m.
    result = _low_deck_run(tmp_path, {"half_freeboard_immersion_deg": LOW_HALF})
    assert _weather_row(result)["required"] == pytest.approx(0.286513, abs=1e-6)


# -- round 5: a supplied deck edge is never discarded ---------------------------
# Legacy config: deck edge given, no half-freeboard angle and no reason. Main
# took T = deck edge. The deck edge bounds the half-freeboard angle from above,
# so a weather row evaluated there that fails is a real fail.
# KG 7.213333 m -> fluid GM = KM 7.333333 - 7.213333 = 0.12 m.
GM_012_ITEMS = [
    {"name": "lightship", "weight_t": 3000.0, "vcg_m": 7.213333333333333,
     "lcg_m": 40.0, "contents": "solid"},
    {"name": "cargo", "weight_t": 2248.0, "vcg_m": 7.213333333333333,
     "lcg_m": 40.0, "contents": "solid"},
]


def _legacy_run(tmp_path, deck_deg):
    settings = copy.deepcopy(SETTINGS)
    settings["loading_condition"]["items"] = copy.deepcopy(GM_012_ITEMS)
    settings["vessel"]["deck_edge_immersion_deg"] = deck_deg
    del settings["vessel"]["half_freeboard_immersion_deg"]
    settings["output_dir"] = str(tmp_path / "results")
    cfg = {"basename": "vessel_stability_screening",
           "vessel_stability_screening": settings,
           "_config_dir_path": str(tmp_path)}
    return router(cfg)["vessel_stability_screening"]


@pytest.mark.parametrize("deck_deg, required", [
    (HALF_FREEBOARD, GM_REQ),   # 140.964208 / (5248 x 0.1875) = 0.143256 m
    (LOW_HALF, 0.286513),       # 140.964208 / (5248 x 0.09375) = 0.286513 m
])
def test_legacy_deck_edge_below_14_still_fails(tmp_path, deck_deg, required):
    result = _legacy_run(tmp_path, deck_deg)
    row = _weather_row(result)
    assert row["required"] == pytest.approx(required, abs=1e-6)
    assert row["status"] == "fail"
    assert "upper bound" in row["description"]
    assert result["screening_status"] == "fail"
    # The missing half-freeboard angle stays an open item.
    assert any("half_freeboard_immersion_deg" in item
               for item in result["status_reasons"])


def test_legacy_deck_edge_above_14_keeps_14_deg(tmp_path):
    # Deck edge 20.556 deg >= 14: T stays 14 deg, GM 0.12 > 0.107732 passes,
    # and the status stays not_evaluated (half-freeboard angle missing).
    result = _legacy_run(tmp_path, DECK_EDGE)
    row = _weather_row(result)
    assert row["required"] == pytest.approx(GM_REQ_14, abs=1e-6)
    assert row["status"] == "pass"
    assert "upper bound" not in row["description"]
    assert result["screening_status"] == "not_evaluated"


@pytest.mark.parametrize("deck_deg", [0.0, -5.0, float("nan")])
def test_legacy_unusable_deck_edge_rejected(tmp_path, deck_deg):
    with pytest.raises(ValueError):
        _legacy_run(tmp_path, deck_deg)


@pytest.mark.parametrize("cast", [np.int32, np.int64, np.float32])
def test_legacy_deck_edge_numpy_types(tmp_path, cast):
    # Deck edge 10 deg: 140.964208 / (5248 tan 10) = 0.152334 m > GM 0.12.
    result = _legacy_run(tmp_path, cast(10))
    assert _weather_row(result)["required"] == pytest.approx(0.152334, abs=1e-6)
    assert result["screening_status"] == "fail"


# -- round 6: an unusable deck edge is refused in a direct max_kg call ----------
# Main raised for a NaN or inf deck edge with weather; the deck edge left the
# weather path, so the contradiction check now validates it itself.
@pytest.mark.parametrize("deck", [
    float("nan"), float("inf"), -float("inf"), np.float32("nan"), 0.0, -1.0,
])
@pytest.mark.parametrize("t_input", [
    {"half_freeboard_not_limiting": "why"},
    {"half_freeboard_immersion_deg": HALF_FREEBOARD},
])
def test_max_kg_unusable_deck_edge_rejected(deck, t_input):
    with pytest.raises(ValueError, match="deck_edge_immersion_deg"):
        max_kg_screening(HEELS, KN, KM, W, weather=WEATHER, include_imo=False,
                         deck_edge_immersion_deg=deck, **t_input)


@pytest.mark.parametrize("deck", [
    True, np.True_, "10", np.timedelta64(10, "s"), complex(10, 0), [10.0],
])
def test_max_kg_non_real_deck_edge_rejected(deck):
    with pytest.raises(TypeError, match="deck_edge_immersion_deg"):
        max_kg_screening(HEELS, KN, KM, W, weather=WEATHER, include_imo=False,
                         deck_edge_immersion_deg=deck,
                         half_freeboard_immersion_deg=HALF_FREEBOARD)


def test_max_kg_valid_deck_edge_unchanged():
    # Deck 20.556 deg with the half angle: 7.333333 - 0.143256 = 7.190077 m
    # analytical; with a reason: 7.333333 - 0.107732 = 7.225602 m.
    for deck in (DECK_EDGE, np.float32(DECK_EDGE), np.int32(21)):
        half = max_kg_screening(
            HEELS, KN, KM, W, weather=WEATHER, include_imo=False,
            deck_edge_immersion_deg=deck,
            half_freeboard_immersion_deg=HALF_FREEBOARD)
        assert half[0].kg_limit_m == pytest.approx(KM - GM_REQ, abs=2e-4)
        why = max_kg_screening(
            HEELS, KN, KM, W, weather=WEATHER, include_imo=False,
            deck_edge_immersion_deg=deck, half_freeboard_not_limiting="why")
        assert why[0].kg_limit_m == pytest.approx(KM - GM_REQ_14, abs=2e-4)


@pytest.mark.parametrize("deck_deg", [0.0, -5.0])
def test_workflow_unusable_deck_edge_named(tmp_path, deck_deg):
    # With no half-freeboard input the error names the deck edge.
    with pytest.raises(ValueError, match="deck_edge_immersion_deg"):
        _legacy_run(tmp_path, deck_deg)


@pytest.mark.parametrize("kwargs", [
    {"half_freeboard_immersion_deg": 14},
    {"half_freeboard_not_limiting": "stated"},
])
def test_half_freeboard_must_immerse_first(kwargs):
    with pytest.raises(ValueError, match="deck_edge_immersion_deg"):
        max_kg_screening(HEELS, KN, KM, W, weather=WEATHER, include_imo=False,
                         deck_edge_immersion_deg=14, **kwargs)
