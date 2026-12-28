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
from types import SimpleNamespace

import numpy as np
import pytest

from digitalmodel.hull_girder_screening.workflow import _peak, router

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
    # For d = 50 - x, |M| = 62500 - 100(0.25)^2/3 - 50d² (linear
    # load ramps at the cargo edges). The limit is 125000 - 2100d.
    # The stationary ratio has mirror peaks. Report the smaller x.
    summary = cfg["hull_girder_screening"]
    assert summary["max_bending_utilization"] == pytest.approx(0.554153278306695, abs=1e-14)
    assert summary["x_max_bending_utilization_m"] == pytest.approx(38.36278115556, abs=1e-8)


def test_peak_keeps_full_maximum_and_breaks_only_relative_ties():
    # The maximum at 70 m is just above the one at 30 m. The 10 m
    # value is within 1e-12 absolute, but outside 1e-12 relative.
    peak = 0.5 + 4e-13
    rows = [SimpleNamespace(x_m=np.int32(x), shear_utilization=value)
            for x, value in [(70, peak), (10, 0.5 - 4e-13), (30, 0.5)]]
    assert _peak(rows, "shear_utilization") == (peak, 30)
    assert _peak(rows[::-1], "shear_utilization") == (peak, 30)


@pytest.mark.parametrize("column", ["x_m", "shear_utilization"])
@pytest.mark.parametrize("bad", [
    True, np.bool_(False), np.ma.masked, np.nan, np.inf, None,
    np.timedelta64(1, "s"), np.datetime64("2020-01-01"), 1j, "bad",
])
def test_peak_rejects_invalid_column(column, bad):
    row = SimpleNamespace(x_m=0, shear_utilization=1)
    setattr(row, column, bad)
    with pytest.raises(ValueError, match=column):
        _peak([row], "shear_utilization")


@pytest.mark.parametrize("settings, field", [
    ({"n_stations": 11.5}, "n_stations"),
    ({"utilization_limit": np.bool_(True)}, "utilization_limit"),
    ({"buoyancy": "box"}, "buoyancy"),
    ({"buoyancy": {"method": "box", "closure_tolerance": "0.1"}}, "closure_tolerance"),
    ({"buoyancy": {"method": "box", "closure_correction": "false"}}, "closure_correction"),
    ({"buoyancy": {"method": "direct", "x_m": [0, 100],
                   "buoyancy_per_m_t": np.ma.array([100, 100], mask=True)}}, "buoyancy_per_m_t"),
    ({"frames": [{"name": "AP", "x_m": False}]}, "x_m"),
    ({"weights": {"lightship": [{"name": "block", "weight_t": "10000",
                                 "x_start_m": 25, "x_end_m": 75}]}}, "weight_t"),
    ({"allowables": {"shear_force": {"x_m": [0, 100], "positive_t": [True, 5000],
                                     "symmetric": True}}}, "positive"),
    ({"section_modulus": {"yield_mpa": 235, "scantlings": {
        "depth_m": "10", "elements": [{"z_m": 1, "area_m2": 1}, {"z_m": 9, "area_m2": 1}]}}}, "depth_m"),
    ({"section_modulus": {"yield_mpa": 235, "scantlings": {
        "depth_m": 10, "elements": [{"z_m": 1, "area_m2": True}, {"z_m": 9, "area_m2": 1}]}}}, "area_m2"),
])
def test_router_refuses_coerced_screen_settings(tmp_path, settings, field):
    with pytest.raises(ValueError, match=field):
        router(_cfg(tmp_path, **settings))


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
    cfg = router(_cfg(tmp_path, n_stations=np.int32(401)))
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
    # d = 25 - x. The smaller root of (2487.5 - 200d²)/(5000 - 160d)
    # differentiated with respect to d is 0.1996376832733 m.
    assert summary["max_shear_utilization"] == "0.4990942082"
    assert summary["x_max_shear_utilization_m"] == "24.80036232"
    assert summary["max_bending_utilization"] == "0.5541532783"
    assert summary["x_max_bending_utilization_m"] == "38.36278116"
    assert summary["max_total_shear_utilization"] == ""
    assert summary["x_max_total_shear_utilization_m"] == ""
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


def test_midship_sagging_governs_section_after_closure(tmp_path):
    """A roundoff slope on the central span must not hide the zero shear."""
    cfg = router(_cfg(
        tmp_path,
        n_stations=np.int32(12),
        weights={
            "lightship": [{"name": "uniform", "weight_t": W, "x_start_m": 0, "x_end_m": L}],
            "tanks": [], "point_weights": [],
        },
        buoyancy={
            "method": "direct", "x_m": np.linspace(0, L, 12),
            "buoyancy_per_m_t": [0, 180, 150, 100, 60, 60, 60, 60, 100, 150, 180, 0],
        },
        allowables={
            "shear_force": {"x_m": [0, L], "positive_t": [5000, 5000], "symmetric": True},
            "bending_moment": {
                "x_m": [0, L], "hogging_t_m": [125000, 125000], "symmetric": True,
            },
        },
        section_modulus={
            "yield_mpa": 235, "approved_sm": {"deck_m3": 0.89, "keel_m3": 0.89},
        },
        frames=[{"name": "Midship", "x_m": L / 2}],
    ))
    result = cfg["hull_girder_screening"]
    # Integrating the first five spans of width h gives V = -20h, M = -190h².
    # The next half span adds (-20/2 + 40/8)h² at zero shear.
    moment = -195 * (L / 11)**2
    stress = abs(moment) * 9.81 / (1000 * 0.89)
    assert result["utilization"][0]["bending_moment_t_m"] == pytest.approx(moment)
    assert result["max_sagging_t_m"] == pytest.approx(moment)
    assert result["x_max_sagging_m"] == pytest.approx(L / 2)
    # IACS UR S11 Rev.10 §S11.3.1.1, ordinary steel (k = 1).
    assert result["max_section_modulus_utilization"] == pytest.approx(stress / 175)
    sagging = {s["location"]: s["check"] for s in result["section_modulus"]
               if s["condition"] == "sagging"}
    assert sagging.keys() == {"deck", "keel"}
    for check in sagging.values():
        assert check["stress_mpa"] == pytest.approx(stress)
        assert not check["passes"]
    assert cfg["screening_status"] == "fail"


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
                    {"name": "deck", "breadth_m": 10.0, "thickness_m": 0.02, "z_m": 5.0},
                    {"name": "bottom", "breadth_m": 10.0, "thickness_m": 0.03, "z_m": 0.0},
                    {"name": "side_p", "height_m": 5.0, "thickness_m": 0.01, "z_m": 2.5},
                    {"name": "side_s", "height_m": 5.0, "thickness_m": 0.01, "z_m": 2.5},
                ],
            },
        },
    )
    cfg = router(cfg)
    result = cfg["hull_girder_screening"]
    assert result["section_properties"]["neutral_axis_m"] == pytest.approx(
        25.0 / 12.0, rel=1e-6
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


def _interior_peak_cfg(tmp_path, wave):
    """Second-reader case (PR #9212): the combined peak lies between knots."""
    def sym(key, v):
        return {"x_m": [0.0, 200.0], key: [v, v], "symmetric": True}

    allowables = {"shear_force": sym("positive_t", 1e4)}
    if wave:
        allowables["bending_moment"] = sym("hogging_t_m", 180_000.0)
        allowables["total_shear_force"] = sym("positive_t", 1e4)
        allowables["total_bending_moment"] = sym("hogging_t_m", 303_000.0)
    else:
        allowables["bending_moment"] = {
            "x_m": [0.0, 60.0, 80.0, 200.0],
            "hogging_t_m": [150_000.0, 150_000.0, 110_000.0, 110_000.0],
            "symmetric": True,
        }
    settings = {
        "length_m": 200.0,
        "n_stations": 11,
        "weights": {
            "lightship": [{"name": "ls", "weight_t": 20_000.0,
                           "x_start_m": 0.0, "x_end_m": 200.0}],
            "tanks": [],
            "point_weights": [
                {"name": "a", "weight_t": 6_000.0, "x_m": 20.0, "extent_m": 10.0},
                {"name": "b", "weight_t": 6_000.0, "x_m": 100.0, "extent_m": 10.0},
            ],
        },
        "buoyancy": {"method": "direct", "x_m": [0, 20, 40, 80, 100, 200],
                     "buoyancy_per_m_t": [100, 100, 300, 300, 100, 100]},
        "allowables": allowables,
        "frames": [{"name": "Fr 72", "x_m": 72.0}, {"name": "Fr 70", "x_m": 70.0}],
        "output_dir": str(tmp_path / "results"),
    }
    if wave:
        settings["wave_loads"] = {"beam_m": 32.0, "block_coefficient": 0.8}
    return {"basename": "hull_girder_screening",
            "hull_girder_screening": settings, "_config_dir_path": str(tmp_path)}


@pytest.mark.parametrize("wave, key, rows, peak, x_peak", [
    # Dense 0.001 m scan of the same case: 1.0108925 at 72.086 m.
    (True, "total_bending_utilization", "total_utilization", 1.0108925, 72.0856),
    # Dense scan: 1.0514860 at 70.515 m (allowable falls 150 000 -> 110 000 t·m).
    (False, "bending_utilization", "utilization", 1.0514860, 70.5149),
])
def test_interior_combined_peak_fails_status(tmp_path, wave, key, rows, peak, x_peak):
    result = router(_interior_peak_cfg(tmp_path, wave))["hull_girder_screening"]
    assert result["screening_status"] == "fail"
    assert result[f"max_{key}"] == pytest.approx(peak, abs=1e-6)
    assert result[f"x_max_{key}_m"] == pytest.approx(x_peak, abs=1e-3)
    # No reporting frame may fail while the hull-wide peak passes.
    frame_peak = max(r["bending_utilization"] for r in result[rows])
    assert result[f"max_{key}"] >= frame_peak
