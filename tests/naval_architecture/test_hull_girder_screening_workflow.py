# ABOUTME: Workflow (router) tests for the hull_girder_screening basename —
# ABOUTME: YAML-config driven SF/BM screening, CSV outputs, status gating.
"""Workflow tests for the ``hull_girder_screening`` basename.

The loading condition is the synthetic box-barge golden fixture derived in
``test_hull_girder_screening.py`` (PNA Vol. I / Hughes & Paik / Barrass &
Derrett box-barge form): L = 100 m, W = 10 000 t over the middle half,
uniform buoyancy -> SF extreme W/4 = 2 500 t at the quarter points and
midship BM = -W L/16 = -62 500 t·m (sagging), closing to ~0 at the ends.
"""

import csv

import numpy as np
import pytest

from digitalmodel.hull_girder_screening.workflow import router

L = 100.0
W = 10_000.0


def _cfg(tmp_path, **overrides):
    settings = {
        "length_m": L,
        "n_stations": 401,
        "weights": {
            "lightship": [
                {"name": "cargo", "weight_t": W, "x_start_m": 25.0, "x_end_m": 75.0},
            ],
            "tanks": [],
            "point_weights": [],
        },
        "buoyancy": {"method": "box"},
        "allowables": {
            "shear_force": {
                "x_m": [0.0, 25.0, 75.0, 100.0],
                "positive_t": [1000.0, 5000.0, 5000.0, 1000.0],
                "negative_t": [1000.0, 5000.0, 5000.0, 1000.0],
            },
            "bending_moment": {
                "x_m": [0.0, 50.0, 100.0],
                "hogging_t_m": [20000.0, 125000.0, 20000.0],
                "sagging_t_m": [20000.0, 125000.0, 20000.0],
            },
        },
        "frames": [
            {"name": "Fr 25", "x_m": 25.0},
            {"name": "Midship", "x_m": 50.0},
            {"name": "Fr 75", "x_m": 75.0},
        ],
        "output_dir": str(tmp_path / "results"),
    }
    settings.update(overrides)
    return {
        "basename": "hull_girder_screening",
        "hull_girder_screening": settings,
        "_config_dir_path": str(tmp_path),
    }


def test_router_matches_golden_fixture(tmp_path):
    cfg = router(_cfg(tmp_path))
    result = cfg["hull_girder_screening"]
    assert result["displacement_t"] == pytest.approx(W, rel=1e-6)
    assert result["lcg_m"] == pytest.approx(50.0, rel=1e-6)
    assert result["max_sagging_t_m"] == pytest.approx(-62_500.0, rel=1e-3)
    assert result["max_sagging_kn_m"] == pytest.approx(-613_125.0, rel=1e-3)
    assert result["max_hogging_t_m"] == 0.0
    assert abs(result["max_shear_t"]) == pytest.approx(2_500.0, rel=1e-2)
    assert result["closure_ok"] is True
    # SF/BM close at the free ends
    last = result["stations"][-1]
    assert abs(last["shear_force_t"]) < 1e-6
    assert abs(last["bending_moment_t_m"]) < 1e-6
    assert cfg["screening_status"] == "pass"
    assert "Screening tier only" in result["governance"]


def test_router_utilization_table(tmp_path):
    cfg = router(_cfg(tmp_path))
    rows = {row["frame"]: row for row in cfg["hull_girder_screening"]["utilization"]}
    assert rows["Midship"]["bending_utilization"] == pytest.approx(0.5, rel=1e-2)
    assert rows["Fr 25"]["shear_utilization"] == pytest.approx(0.5, rel=1e-2)
    assert all(row["status"] == "pass" for row in rows.values())
    # The summary covers the whole hull, not only the three frames. With
    # s = x - 25: M = 31250 + 2500 s - 50 s^2 and allowable = 72500 + 2100 s.
    # dr/ds = 0 at s^2 + 69.0476 s - 1101.19 = 0, so s = 13.362 and r = 0.5542.
    summary = cfg["hull_girder_screening"]
    assert summary["max_bending_utilization"] == pytest.approx(0.5542, rel=1e-3)
    assert abs(summary["x_max_bending_utilization_m"] - 50.0) == pytest.approx(
        50.0 - 38.362, abs=0.25
    )


def test_router_flags_allowable_exceedance(tmp_path):
    cfg = _cfg(
        tmp_path,
        allowables={
            "bending_moment": {
                "x_m": [0.0, 100.0],
                "hogging_t_m": [50000.0, 50000.0],
                "sagging_t_m": [50000.0, 50000.0],
            }
        },
    )
    cfg = router(cfg)
    result = cfg["hull_girder_screening"]
    assert cfg["screening_status"] == "fail"
    mid = [r for r in result["utilization"] if r["frame"] == "Midship"][0]
    assert mid["status"] == "fail"
    assert mid["bending_utilization"] == pytest.approx(1.25, rel=1e-2)


@pytest.mark.parametrize("invalid", [float("nan"), float("inf"), -float("inf")])
@pytest.mark.parametrize("index", range(3))
@pytest.mark.parametrize(
    ("field", "curve_field"),
    [("x_m", "x_m"), ("hogging_t_m", "positive"), ("sagging_t_m", "negative")],
)
def test_router_rejects_nonfinite_bending_allowables(
    tmp_path, field, curve_field, index, invalid
):
    """The synthetic golden fixture's finite shear cannot mask invalid bending."""
    cfg = _cfg(tmp_path)
    bending = cfg["hull_girder_screening"]["allowables"]["bending_moment"]
    bending[field][index] = invalid
    with pytest.raises(ValueError, match=rf"{curve_field}.*finite"):
        router(cfg)


def test_router_writes_report_pack_ready_csvs(tmp_path):
    cfg = router(_cfg(tmp_path))
    result = cfg["hull_girder_screening"]
    stations_csv = (
        tmp_path / "results" / "hull_girder_screening_hull_girder_stations.csv"
    )
    utilization_csv = (
        tmp_path / "results" / "hull_girder_screening_hull_girder_utilization.csv"
    )
    summary_csv = (
        tmp_path / "results" / "hull_girder_screening_hull_girder_summary.csv"
    )
    for path in (stations_csv, utilization_csv, summary_csv):
        assert path.exists()
    with stations_csv.open() as stream:
        rows = list(csv.DictReader(stream))
    assert len(rows) == 401
    assert set(rows[0]) == {
        "x_m", "weight_per_m_t", "buoyancy_per_m_t",
        "shear_force_t", "bending_moment_t_m",
    }
    with summary_csv.open() as stream:
        summary = list(csv.DictReader(stream))[0]
    assert summary["screening_status"] == "pass"
    assert float(summary["max_sagging_t_m"]) == pytest.approx(
        result["max_sagging_t_m"], rel=1e-9
    )


def test_router_default_frames_from_allowable_knots(tmp_path):
    cfg = _cfg(tmp_path)
    del cfg["hull_girder_screening"]["frames"]
    cfg = router(cfg)
    frames = [r["x_m"] for r in cfg["hull_girder_screening"]["utilization"]]
    assert frames == [0.0, 25.0, 50.0, 75.0, 100.0]


def test_router_hydrostatics_table_mode(tmp_path):
    cfg = _cfg(
        tmp_path,
        buoyancy={
            "method": "hydrostatics_table",
            "stations": [
                {"x_m": 0.0, "drafts_m": [0.0, 10.0], "areas_m2": [0.0, 200.0]},
                {"x_m": 100.0, "drafts_m": [0.0, 10.0], "areas_m2": [0.0, 200.0]},
            ],
        },
        water_density_t_m3=1.025,
    )
    cfg = router(cfg)
    result = cfg["hull_girder_screening"]
    # box hull B=20 m: even-keel draft = W/(rho*B*L) = 4.878 m
    assert result["equilibrium"]["method"] == "hydrostatics_table"
    assert result["equilibrium"]["draft_mean_m"] == pytest.approx(
        W / (1.025 * 20.0 * L), rel=1e-3
    )
    assert abs(result["equilibrium"]["trim_m"]) < 1e-3
    assert result["closure_ok"] is True
    assert result["max_sagging_t_m"] == pytest.approx(-62_500.0, rel=1e-3)


def test_router_direct_buoyancy_mode(tmp_path):
    cfg = _cfg(
        tmp_path,
        buoyancy={
            "method": "direct",
            "x_m": [0.0, 100.0],
            "buoyancy_per_m_t": [100.0, 100.0],
        },
    )
    cfg = router(cfg)
    result = cfg["hull_girder_screening"]
    assert result["equilibrium"]["method"] == "direct"
    assert result["max_sagging_t_m"] == pytest.approx(-62_500.0, rel=1e-3)


def test_router_section_modulus_approved(tmp_path):
    cfg = _cfg(
        tmp_path,
        section_modulus={
            "yield_mpa": 235.0,
            "approved_sm": {"deck_m3": 5.0, "keel_m3": 5.5, "source": "loading manual"},
        },
    )
    cfg = router(cfg)
    result = cfg["hull_girder_screening"]
    screens = result["section_modulus"]
    assert len(screens) == 4  # deck/keel x hog/sag
    sag_deck = [
        s for s in screens if s["condition"] == "sagging" and s["location"] == "deck"
    ][0]
    assert sag_deck["check"]["stress_mpa"] == pytest.approx(122.625, rel=1e-3)
    assert sag_deck["check"]["utilization"] == pytest.approx(0.7007, rel=1e-3)
    assert result["max_section_modulus_utilization"] == pytest.approx(0.7007, rel=1e-3)
    assert cfg["screening_status"] == "pass"


def test_router_section_modulus_scantlings(tmp_path):
    cfg = _cfg(
        tmp_path,
        section_modulus={
            "yield_mpa": 235.0,
            "scantlings": {
                "depth_m": 5.0,
                "elements": [
                    {"name": "deck", "breadth_m": 10.0, "thickness_m": 0.02, "z_m": 4.99},
                    {"name": "bottom", "breadth_m": 10.0, "thickness_m": 0.03, "z_m": 0.015},
                    {"name": "side_p", "height_m": 5.0, "thickness_m": 0.01, "z_m": 2.5},
                    {"name": "side_s", "height_m": 5.0, "thickness_m": 0.01, "z_m": 2.5},
                ],
            },
        },
    )
    cfg = router(cfg)
    result = cfg["hull_girder_screening"]
    assert result["section_properties"]["neutral_axis_m"] == pytest.approx(
        (0.2 * 4.99 + 0.3 * 0.015 + 0.1 * 2.5) / 0.6, rel=1e-6
    )
    assert result["section_modulus"][0]["sm_source"] == "scantlings"


def test_router_wave_loads_total_utilization(tmp_path):
    """IACS UR S11 wave loads + total allowables: the total (sw + wave)
    utilisation table, CSV and summary fields are emitted and gate status."""
    cfg = router(
        _cfg(
            tmp_path,
            wave_loads={"beam_m": 20.0, "block_coefficient": 0.9},
            allowables={
                "shear_force": {
                    "x_m": [0.0, 25.0, 75.0, 100.0],
                    "positive_t": [1000.0, 5000.0, 5000.0, 1000.0],
                    "symmetric": True,
                },
                "bending_moment": {
                    "x_m": [0.0, 50.0, 100.0],
                    "hogging_t_m": [20000.0, 125000.0, 20000.0],
                    "symmetric": True,
                },
                "total_shear_force": {
                    "x_m": [0.0, 100.0],
                    "positive_t": [8000.0, 8000.0],
                    "symmetric": True,
                },
                "total_bending_moment": {
                    "x_m": [0.0, 50.0, 100.0],
                    "hogging_t_m": [50000.0, 250000.0, 50000.0],
                    "symmetric": True,
                },
            },
        )
    )
    result = cfg["hull_girder_screening"]
    # C = 10.75 - 2^1.5 for L = 100 m (S11.2.2.1, 90–300 m)
    assert result["wave_loads"]["wave_coefficient"] == pytest.approx(
        10.75 - 2.0**1.5, rel=1e-9
    )
    assert result["wave_loads"]["code_reference"] == (
        "IACS UR S11 Rev.10 (Dec 2020) S11.2.2.1-S11.2.2.2"
    )
    rows = {row["frame"]: row for row in result["total_utilization"]}
    mid = rows["Midship"]
    # sagging governs: |sw sag + wave sag| vs the total sagging allowable
    assert mid["governing_bending"] == "sagging"
    assert mid["total_sagging_t_m"] == pytest.approx(
        mid["sw_bending_t_m"] + mid["wave_sagging_t_m"], rel=1e-9
    )
    assert mid["bending_utilization"] == pytest.approx(
        abs(mid["total_sagging_t_m"]) / 250000.0, rel=1e-6
    )
    assert cfg["screening_status"] == "pass"
    # The whole-hull maximum is at least the largest reported frame value.
    assert result["max_total_bending_utilization"] >= max(
        r["bending_utilization"] for r in result["total_utilization"]
    )
    # stations CSV gains the wave/total envelope columns
    stations_csv = (
        tmp_path / "results" / "hull_girder_screening_hull_girder_stations.csv"
    )
    with stations_csv.open() as stream:
        header = set(next(csv.reader(stream)))
    assert {
        "wave_hogging_t_m", "wave_sagging_t_m",
        "wave_shear_positive_t", "wave_shear_negative_t",
        "total_hogging_t_m", "total_sagging_t_m",
        "total_shear_positive_t", "total_shear_negative_t",
    } <= header
    total_csv = (
        tmp_path / "results"
        / "hull_girder_screening_hull_girder_total_utilization.csv"
    )
    assert total_csv.exists()
    assert result["total_utilization_csv"].endswith(
        "hull_girder_total_utilization.csv"
    )


def test_router_total_allowable_exceedance_fails_status(tmp_path):
    cfg = router(
        _cfg(
            tmp_path,
            wave_loads={"beam_m": 20.0, "block_coefficient": 0.9},
            allowables={
                "total_bending_moment": {
                    "x_m": [0.0, 100.0],
                    "hogging_t_m": [80000.0, 80000.0],
                    "sagging_t_m": [80000.0, 80000.0],
                },
            },
            frames=[{"name": "Midship", "x_m": 50.0}],
        )
    )
    result = cfg["hull_girder_screening"]
    assert cfg["screening_status"] == "fail"
    assert result["total_utilization"][0]["status"] == "fail"
    # still-water screen alone has no allowables here -> no still-water gate
    assert result["max_bending_utilization"] is None


def test_router_total_allowables_require_wave_loads(tmp_path):
    cfg = _cfg(
        tmp_path,
        allowables={
            "total_bending_moment": {
                "x_m": [0.0, 100.0],
                "hogging_t_m": [80000.0, 80000.0],
                "sagging_t_m": [80000.0, 80000.0],
            },
        },
    )
    with pytest.raises(ValueError, match="wave_loads"):
        router(cfg)


def test_router_section_modulus_reuses_wave_loads_inputs(tmp_path):
    """section_modulus without its own wave block reuses the S11 inputs from
    wave_loads, so the SM screen combines still-water + wave."""
    cfg = router(
        _cfg(
            tmp_path,
            wave_loads={"beam_m": 20.0, "block_coefficient": 0.9},
            section_modulus={
                "yield_mpa": 235.0,
                "approved_sm": {"deck_m3": 5.0, "source": "loading manual"},
            },
        )
    )
    screens = cfg["hull_girder_screening"]["section_modulus"]
    sag = [s for s in screens if s["condition"] == "sagging"][0]
    assert sag["wave_kn_m"] < 0.0
    assert abs(sag["moment_kn_m"]) > abs(sag["still_water_kn_m"])


def test_router_without_wave_loads_keeps_legacy_outputs(tmp_path):
    cfg = router(_cfg(tmp_path))
    result = cfg["hull_girder_screening"]
    assert result["wave_loads"] is None
    assert result["total_utilization"] == []
    assert result["total_utilization_csv"] is None
    assert result["max_total_bending_utilization"] is None
    assert "wave_hogging_t_m" not in result["stations"][0]


def test_router_requires_weights(tmp_path):
    cfg = _cfg(tmp_path)
    del cfg["hull_girder_screening"]["weights"]
    with pytest.raises(ValueError, match="weights"):
        router(cfg)


def test_router_rejects_unknown_buoyancy_method(tmp_path):
    cfg = _cfg(tmp_path, buoyancy={"method": "magic"})
    with pytest.raises(ValueError, match="buoyancy.method"):
        router(cfg)


def test_router_rejects_double_section_modulus_source(tmp_path):
    cfg = _cfg(
        tmp_path,
        section_modulus={
            "yield_mpa": 235.0,
            "approved_sm": {"deck_m3": 5.0},
            "scantlings": {"elements": []},
        },
    )
    with pytest.raises(ValueError, match="exactly one"):
        router(cfg)


def test_engine_registers_basename():
    from pathlib import Path

    import digitalmodel

    source = (Path(digitalmodel.__file__).parent / "engine.py").read_text(
        encoding="utf-8"
    )
    assert 'basename == "hull_girder_screening"' in source


def _box(tmp_path, cargo=0, shear=3000, moment=80000, **overrides):
    loads = [{"name": "hull", "weight_t": 2000, "x_start_m": 0, "x_end_m": 100}]
    if cargo:
        loads.append({"name": "cargo", "weight_t": cargo, "x_start_m": 25, "x_end_m": 75})
    return _cfg(tmp_path, weights={"lightship": loads, "tanks": [], "point_weights": []},
                allowables={
                    "shear_force": {"x_m": [0, 100], "positive_t": [shear] * 2, "symmetric": True},
                    "bending_moment": {"x_m": [0, 100], "hogging_t_m": [moment] * 2, "symmetric": True},
                }, **overrides)


@pytest.mark.parametrize("count", [21, 24])
def test_box_shear_at_load_steps(tmp_path, count):
    result = router(_box(tmp_path, 4000, shear=975, n_stations=count))["hull_girder_screening"]
    assert abs(result["max_shear_t"]) == pytest.approx(4000 / 100 * 25)
    assert result["max_shear_utilization"] == pytest.approx(1000 / 975)
    assert result["screening_status"] == "fail"
    assert len(result["stations"]) == count


@pytest.mark.parametrize("length,count", [(122, 15), (120, 23), (100, 23)])
def test_exported_weight_at_rounded_midship_step(tmp_path, length, count):
    # linspace rounds midship down in the first two cases and up in the third.
    mid = length // 2
    loads = [
        {"name": "hull", "weight_t": 20 * length, "x_start_m": 0, "x_end_m": length},
        {"name": "cargo", "weight_t": 20 * mid, "x_start_m": np.int32(mid), "x_end_m": length},
    ]
    cfg = _cfg(tmp_path, length_m=length, n_stations=np.int32(count), frames=[],
               allowables={}, weights={"lightship": loads, "tanks": [], "point_weights": []})
    result = router(cfg)["hull_girder_screening"]
    with open(result["stations_csv"], encoding="utf-8", newline="") as stream:
        rows = list(csv.DictReader(stream))
    x = [float(row["x_m"]) for row in rows]
    density = [float(row["weight_per_m_t"]) for row in rows]
    assert len(rows) == count
    assert x[count // 2] == pytest.approx(mid)
    assert density[count // 2] == pytest.approx((20 + 40) / 2)
    assert density == [row["weight_per_m_t"] for row in result["stations"]]
    exported = sum((b - a) * (u + v) / 2 for a, b, u, v in zip(x, x[1:], density, density[1:]))
    assert exported == pytest.approx(20 * length + 20 * mid)
    assert exported == pytest.approx(result["displacement_t"])


def test_direct_buoyancy_between_stations(tmp_path):
    x, b = [0], [20]
    for centre, delta in [(12.5, 10), (37.5, -10), (62.5, -10), (87.5, 10)]:
        x.extend([centre - 2.5, centre, centre + 2.5])
        b.extend([20, 20 + delta, 20])
    direct = {"method": "direct", "x_m": x + [100], "buoyancy_per_m_t": b + [20]}
    result = router(_box(tmp_path, n_stations=21, moment=500, buoyancy=direct))["hull_girder_screening"]
    # Two opposite triangles of 25 t each, 25 m apart on the aft half.
    assert result["max_sagging_t_m"] == pytest.approx(-25 * 25)
    assert result["screening_status"] == "fail"


def test_hydrostatic_knots_do_not_depend_on_reporting_frames(tmp_path):
    table = {
        "method": "hydrostatics_table",
        "stations": [
            {"x_m": np.int32(x), "drafts_m": [0, 6], "areas_m2": [0, a]}
            for x, a in [(0, 0), (5, 10), (15, 120), (85, 120), (95, 10), (100, 0)]
        ],
    }
    # At 6 m draft the aft half consists of two ramps and a rectangle.
    # Split the second ramp into a rectangle and a triangle for its moment.
    volume = 2 * (25 + 100 + 550 + 4200)
    first = 25 * (50 - 10 / 3) + 100 * 40 + 550 * (45 - 20 / 3) + 4200 * 17.5
    hog = 20 * 50**2 / 2 - 2000 * first / volume
    for positions in [(15, 85), (5, 15, 85, 95)]:
        frames = [{"name": str(x), "x_m": x} for x in positions]
        cfg = _box(tmp_path, n_stations=11, moment=4100, buoyancy=table, frames=frames)
        result = router(cfg)["hull_girder_screening"]
        assert result["max_hogging_t_m"] == pytest.approx(hog)
        assert result["max_bending_utilization"] == pytest.approx(hog / 4100)
        assert result["screening_status"] == "fail"
        assert result["closure_ok"] is True
        assert result["equilibrium"]["draft_mean_m"] == pytest.approx(6 * 2000 / (1.025 * volume))
        assert result["equilibrium"]["trim_m"] == pytest.approx(0)
        assert len(result["stations"]) == 11
        assert [row["x_m"] for row in result["utilization"]] == list(positions)


@pytest.mark.parametrize("count", [np.int32(11), 401])
@pytest.mark.parametrize("frames", [[], [{"name": "F96", "x_m": 96}]])
def test_trimmed_taper_balances_quadratic_buoyancy(tmp_path, count, frames):
    table = {
        "method": "hydrostatics_table",
        "stations": [
            {"x_m": x, "drafts_m": [0, 6], "areas_m2": [0, area]}
            for x, area in [(0, 120), (92, 120), (100, 0)]
        ],
    }
    cfg = _box(tmp_path, n_stations=count, moment=500, buoyancy=table, frames=frames)
    cfg["hull_girder_screening"]["weights"]["lightship"][0]["lcg_m"] = 40
    result = router(cfg)["hull_girder_screening"]

    # b = (a + cx) f, where f is 1 to 92 m then tapers to zero at 100 m.
    # Integrate x^k f for k = 0, 1, 2 and balance weight and first moment.
    i0, i1, i2 = 96, 13832 / 3, 295424
    det = i0 * i2 - i1**2
    a = (2000 * i2 - 80000 * i1) / det
    c = (80000 * i0 - 2000 * i1) / det
    # Before the taper, q = 32 - a - (0.24 + c)x. Set its integral to zero.
    peak = 2 * (32 - a) / (0.24 + c)
    hog = (32 - a) * peak**2 / 6
    assert result["max_hogging_t_m"] == pytest.approx(hog, abs=1e-6)
    assert result["x_max_hogging_m"] == pytest.approx(peak, abs=1e-6)
    assert result["max_bending_utilization"] == pytest.approx(hog / 500)
    assert result["screening_status"] == "fail"
    assert result["equilibrium"]["draft_aft_m"] == pytest.approx(a / 20.5)
    assert result["equilibrium"]["draft_fwd_m"] == pytest.approx((a + 100 * c) / 20.5)
    assert abs(result["closure_moment_fraction"]) < 1e-9
    assert len(result["stations"]) == count
    if frames:
        # On the last 4 m, measure u from the bow. q = 8 + 0.24u - b(100-u).
        # The lever arm at x=96 is 4-u.
        bm96 = 8 * 4**2 / 2 + (0.24 - (a + 100 * c) / 8) * 4**3 / 6 + c / 8 * 4**4 / 12
        assert result["utilization"][0]["bending_moment_t_m"] == pytest.approx(bm96)


def test_trim_crosses_draft_knot_between_stations(tmp_path):
    # Choose T = 1.37 - x/100. At unit density the load is 20T plus
    # a triangle of height 3.7 t/m and base 37 m above the 1 m draft knot.
    stations = [{"x_m": x, "drafts_m": [0, 1, 3], "areas_m2": [0, 20, 80]}
                for x in (0, 100)]
    table = {"method": "hydrostatics_table", "stations": stations, "closure_correction": False}
    cfg = _box(tmp_path, n_stations=11, buoyancy=table, water_density_t_m3=np.int32(1))
    weight = 20 * 0.87 * 100 + 3.7 * 37 / 2
    first = 27.4 * 100**2 / 2 - 0.2 * 100**3 / 3 + 3.7 * 37**2 / 6
    cfg["hull_girder_screening"]["weights"]["lightship"][0].update(
        weight_t=weight, lcg_m=first / weight
    )
    result = router(cfg)["hull_girder_screening"]
    assert result["equilibrium"]["draft_aft_m"] == pytest.approx(1.37, abs=1e-9)
    assert result["equilibrium"]["draft_fwd_m"] == pytest.approx(0.37, abs=1e-9)
    # Integrate the linear weight minus 20T to 40 m and subtract the triangle.
    slope = 12 * (first - 50 * weight) / 100**3
    bm = (weight / 100 - 50 * slope - 27.4) * 40**2 / 2 + (slope + 0.2) * 40**3 / 6
    assert result["stations"][4]["bending_moment_t_m"] == pytest.approx(
        bm - 3.7 * 37 / 2 * (40 - 37 / 3)
    )


@pytest.mark.parametrize("column", ["x_m", "drafts_m", "areas_m2"])
def test_missing_hydrostatic_column(tmp_path, column):
    stations = [{"x_m": x, "drafts_m": [0, 6], "areas_m2": [0, 120]} for x in (0, 100)]
    for station in stations:
        del station[column]
    with pytest.raises(ValueError, match=column):
        router(_box(tmp_path, buoyancy={"method": "hydrostatics_table", "stations": stations}))


def test_hydrostatic_density_requires_a_value_when_supplied(tmp_path):
    stations = [{"x_m": x, "drafts_m": [0, 6], "areas_m2": [0, 120]} for x in (0, 100)]
    table = {"method": "hydrostatics_table", "stations": stations}
    with pytest.raises(ValueError, match="water_density_t_m3"):
        router(_box(tmp_path, buoyancy=table, water_density_t_m3=None))


def test_masked_integer_in_buoyancy_curve(tmp_path):
    direct = {"method": "direct", "x_m": [0, 100],
              "buoyancy_per_m_t": [20, np.ma.array(20, mask=True)]}
    with pytest.raises(ValueError, match="buoyancy"):
        router(_box(tmp_path, buoyancy=direct))


def test_nearly_uniform_load_finds_midship_sagging_without_frame(tmp_path):
    cfg = _box(tmp_path, cargo=9000, n_stations=12, moment=55500, frames=[])
    result = router(cfg)["hull_girder_screening"]
    # The two shear triangles up to midship each have base L/4 and height W/4.
    sag = -9000 * 100 / 16
    assert result["max_sagging_t_m"] == pytest.approx(sag)
    assert result["x_max_sagging_m"] == pytest.approx(50)
    assert result["max_bending_utilization"] == pytest.approx(-sag / 55500)
    assert result["screening_status"] == "fail"


def test_wave_shear_knot_uses_hull_span_without_frame(tmp_path):
    wave = {"length_m": np.int32(94), "beam_m": 20, "block_coefficient": 0.9}
    cfg = _box(tmp_path, n_stations=np.int32(11), frames=[], wave_loads=wave)
    settings = cfg["hull_girder_screening"]
    settings["weights"]["lightship"].append(
        {"name": "cargo", "weight_t": 2000, "x_start_m": 10, "x_end_m": 90}
    )
    settings["allowables"].update(
        total_shear_force={"x_m": [0, 100], "positive_t": [880] * 2, "symmetric": True},
        total_bending_moment={"x_m": [0, 100], "hogging_t_m": [100000] * 2, "symmetric": True},
    )
    result = router(cfg)["hull_girder_screening"]
    # At 85% of the hull span F1 is still unity. Rule length sets the amplitude.
    sw = 20 * 85 + 25 * (85 - 10) - 40 * 85
    c = 10.75 - ((300 - 94) / 100) ** 1.5
    wave_shear = 0.30 * c * 94 * 20 * (0.9 + 0.7) / 9.81
    assert result["max_total_shear_utilization"] == pytest.approx((sw + wave_shear) / 880)
    assert result["x_max_total_shear_utilization_m"] == pytest.approx(85)
    assert result["screening_status"] == "fail"


def test_station_count_does_not_truncate(tmp_path):
    with pytest.raises(ValueError, match="n_stations"):
        router(_box(tmp_path, n_stations=11.5))


def test_null_rule_length_is_not_an_omitted_length(tmp_path):
    wave = {"length_m": None, "beam_m": 20, "block_coefficient": 0.9}
    with pytest.raises(ValueError, match="length_m"):
        router(_box(tmp_path, wave_loads=wave))


def test_wave_breakpoint_between_stations(tmp_path):
    cfg = _box(tmp_path, n_stations=11, wave_loads={"beam_m": 20, "block_coefficient": 0.9},
               frames=[{"name": "forward", "x_m": 65}])
    cfg["hull_girder_screening"]["allowables"].update(
        total_shear_force={"x_m": [0, 100], "positive_t": [2000] * 2, "symmetric": True},
        total_bending_moment={"x_m": [0, 65, 100], "hogging_t_m": [40000, 27500, 40000],
                              "symmetric": True})
    result = router(cfg)["hull_girder_screening"]
    # S11.2.2.1, M = 1 at 0.65 L.
    sag = -0.11 * (10.75 - 2**1.5) * 100**2 * 20 * 1.6 / 9.81
    assert result["total_utilization"][0]["wave_sagging_t_m"] == pytest.approx(sag)
    assert result["max_total_bending_utilization"] == pytest.approx(-sag / 27500)
    assert result["screening_status"] == "fail"


def test_scantling_plates_on_moulded_lines(tmp_path):
    web = {"height_m": 8, "thickness_m": 0.02, "z_m": 4}
    plates = [{"breadth_m": 20, "thickness_m": 0.016, "z_m": z} for z in (0, 8)]
    section = {"yield_mpa": 235, "scantlings": {"depth_m": 8, "elements": [web, web, *plates]}}
    result = router(_box(tmp_path, 8500, section_modulus=section))["hull_girder_screening"]
    # Parallel axes about mid-depth, with deck and keel each 4 m from the axis.
    inertia = 2 * (0.02 * 8**3 / 12 + 20 * 0.016**3 / 12 + 20 * 0.016 * 4**2)
    for key in ("sm_deck_m3", "sm_keel_m3"):
        assert result["section_properties"][key] == pytest.approx(inertia / 4)


@pytest.mark.parametrize("element", [
    {"height_m": 10, "thickness_m": 0.02, "z_m": 5},
    {"breadth_m": 20, "thickness_m": 0.02, "z_m": 0.008},
])
def test_scantling_extremes_outside_section(tmp_path, element):
    elements = [element, element, {"breadth_m": 20, "thickness_m": 0.016, "z_m": 0.008},
                {"breadth_m": 20, "thickness_m": 0.016, "z_m": 7.992}]
    section = {"yield_mpa": 235, "scantlings": {"depth_m": 8, "elements": elements}}
    with pytest.raises(ValueError, match="depth_m"):
        router(_box(tmp_path, 8500, section_modulus=section))
    if "height_m" in element:
        section["scantlings"]["depth_m"] = 10
        result = router(_box(tmp_path, 8500, section_modulus=section))["hull_girder_screening"]
        assert result["section_properties"]["sm_deck_m3"] == pytest.approx(2.45372, rel=1e-5)
        assert result["screening_status"] == "fail"


def test_closure_requires_boolean(tmp_path):
    direct = {"method": "direct", "x_m": [0, 100], "buoyancy_per_m_t": [19.92] * 2,
              "closure_correction": "false"}
    with pytest.raises(ValueError, match="closure_correction"):
        router(_box(tmp_path, moment=200, buoyancy=direct))
    direct["closure_correction"] = False
    result = router(_box(tmp_path, moment=200, buoyancy=direct))["hull_girder_screening"]
    assert result["max_hogging_t_m"] == pytest.approx(0.08 * 100**2 / 2)
    assert result["screening_status"] == "fail"


@pytest.mark.parametrize("invalid", [False, 0, "", {}])
def test_tanks_must_be_a_list(tmp_path, invalid):
    cfg = _box(tmp_path)
    cfg["hull_girder_screening"]["weights"]["tanks"] = invalid
    with pytest.raises(ValueError, match="tanks"):
        router(cfg)


def test_boolean_tank_weight_is_not_a_tonne(tmp_path):
    cfg = _box(tmp_path)
    cfg["hull_girder_screening"]["weights"]["tanks"].append(
        {"name": "tank", "weight_t": True, "x_start_m": 49, "x_end_m": 51})
    with pytest.raises(ValueError, match="weight_t"):
        router(cfg)


def test_duplicate_hydrostatic_positions(tmp_path):
    stations = [{"x_m": x, "drafts_m": [0, 5], "areas_m2": [0, 100]} for x in [0, 100, 100]]
    table = {"method": "hydrostatics_table", "stations": stations}
    with pytest.raises(ValueError, match="duplicate"):
        router(_box(tmp_path, buoyancy=table))


_AFT = {"name": "aft", "weight_t": 2000, "x_start_m": 25, "x_end_m": 30, "lcg_m": 28.25}
_FWD = {"name": "fwd", "weight_t": 2000, "x_start_m": 70, "x_end_m": 75, "lcg_m": 71.75}


def test_linear_load_moment_and_interior_extremum(tmp_path):
    cfg = _box(tmp_path, n_stations=21, moment=13200)
    cfg["hull_girder_screening"]["weights"]["lightship"] += [dict(_AFT), dict(_FWD)]
    result = router(cfg)["hull_girder_screening"]
    # Buoyancy 60 t/m. The aft load is 40 + 144 (x - 25) t/m on 25-30 m, so
    # shear -1000 + 72 u**2 vanishes at u = sqrt(1000 / 72) past 25 m.
    u = (1000 / 72) ** 0.5
    sag = -20 * (25 + u) ** 2 + 20 * u**2 + 24 * u**3
    assert result["x_max_sagging_m"] == pytest.approx(25 + u)
    assert result["max_sagging_t_m"] == pytest.approx(sag)  # -14,984.52 t·m
    assert result["max_bending_utilization"] == pytest.approx(-sag / 13200)
    assert result["screening_status"] == "fail"
    at_30 = next(r for r in result["stations"] if r["x_m"] == 30)
    assert at_30["bending_moment_t_m"] == pytest.approx(-40 * 30**2 / 2 + 2000 * 1.75)


def test_linear_load_lcg_sets_hydrostatic_trim(tmp_path):
    stations = [{"x_m": x, "drafts_m": [0, 6], "areas_m2": [0, 120]} for x in (0, 100)]
    cfg = _box(tmp_path, n_stations=21,
               buoyancy={"method": "hydrostatics_table", "stations": stations})
    cfg["hull_girder_screening"]["weights"]["lightship"].append(dict(_AFT))
    result = router(cfg)["hull_girder_screening"]
    assert result["lcg_m"] == pytest.approx((2000 * 50 + 2000 * 28.25) / 4000)
    assert abs(result["closure_moment_fraction"]) < 1e-9
    assert result["closure_ok"] is True
    # Linear buoyancy 1.025 x 20 T(x): mean draft 4000 / 2050 m and slope
    # 12 x 4000 x (39.125 - 50) / 100**3 / 20.5 per metre.
    trim = 12 * 4000 * (39.125 - 50) / 100**3 / 20.5 * 100
    assert result["equilibrium"]["trim_m"] == pytest.approx(trim)
    assert result["equilibrium"]["draft_mean_m"] == pytest.approx(4000 / 2050)


@pytest.mark.parametrize("lcg", [float("nan"), True, np.bool_(True), np.timedelta64(1, "s"),
                                 "28.25 m", 28.25 + 0j, np.ma.masked])
def test_linear_load_lcg_domain(tmp_path, lcg):
    cfg = _box(tmp_path, n_stations=21)
    cfg["hull_girder_screening"]["weights"]["lightship"].append({**_AFT, "lcg_m": lcg})
    with pytest.raises(ValueError, match="lcg_m"):
        router(cfg)


def test_numpy_integer_loads_match_floats(tmp_path):
    cfg = _box(tmp_path, n_stations=21, moment=13200)
    load = {**_AFT, "weight_t": np.int32(2000), "x_start_m": np.int32(25),
            "x_end_m": np.int64(30)}
    cfg["hull_girder_screening"]["weights"]["lightship"] += [load, dict(_FWD)]
    result = router(cfg)["hull_girder_screening"]
    assert result["max_sagging_t_m"] == pytest.approx(-14984.519975)
