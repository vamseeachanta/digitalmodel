"""Miner damage from E301 studless chain and API 2SK component curves."""

import math
import subprocess
import sys

import numpy as np

import pytest

from digitalmodel.mooring_fatigue import workflow
from digitalmodel.mooring_fatigue.curves import MOORING_CURVES

CHAIN = "DNVGL-OS-E301:studless_chain"
WIRE = "API-RP-2SK:stranded_rope"


def screen(tmp_path, curve=CHAIN, dff=3, **loads):
    line = {"material": MOORING_CURVES[curve].material, "area_mm2": 10000, **loads}
    settings = {
        "design_life_years": 20,
        "dff": dff,
        "lines": [line],
        "sn_curve": {"curve": curve},
        "output_dir": tmp_path,
    }
    return workflow.router({"mooring_fatigue": settings})["mooring_fatigue"]


@pytest.mark.parametrize("bins", [1, 20])
def test_counted_ranges_govern_miner_damage(tmp_path, bins):
    r = screen(
        tmp_path, stress_history_MPa=[10, 110, 10, 20, 10], n_repeats=21000, n_bins=bins
    )
    assert r["governing_damage"] == pytest.approx(21000 * (100**3 + 10**3) / 6e10)
    assert r["screening_status"] == "fail"


def test_single_api_range_keeps_its_ratio(tmp_path):
    r = screen(
        tmp_path,
        curve="API-RP-2SK:studless_chain",
        orq_breaking_strength_kN=5000,
        tension_history_kN=[1000, 1500, 1000],
        n_repeats=60000,
    )
    assert r["governing_damage"] == pytest.approx(60000 * 0.1**3 / 316)
    assert r["screening_status"] == "pass"


def test_repeated_block_has_only_two_free_ends(tmp_path):
    r = screen(tmp_path, stress_history_MPa=[60, 110, 10, 60], n_repeats=30000)
    assert r["governing_damage"] == pytest.approx((29999.5 * 100**3 + 50**3) / 6e10)
    assert r["screening_status"] == "fail"


def test_dff_cannot_shorten_service_life(tmp_path):
    bins = [{"stress_range_MPa": 100, "cycles": 90000}]
    with pytest.raises(ValueError, match="dff"):
        screen(tmp_path, dff=0.5, stress_range_bins=bins)
    assert screen(tmp_path, dff=1, stress_range_bins=bins)[
        "governing_dff_margin"
    ] == pytest.approx(2 / 3)


@pytest.mark.parametrize("route", ["stress_history_MPa", "tension_history_kN"])
def test_empty_history_refused_before_native_counter(tmp_path, monkeypatch, route):
    monkeypatch.setattr(
        workflow, "rainflow_count", lambda _: pytest.fail("counter entered")
    )
    with pytest.raises(ValueError, match="samples"):
        screen(tmp_path, n_repeats=1, **{route: []})


@pytest.mark.parametrize(
    "loads",
    [
        {"tension_range_bins": [{"range": 5500, "cycles": 1}]},
        {"tension_history_kN": [4900, 5000, 4900], "n_repeats": 1},
    ],
)
def test_wire_breaking_limit(tmp_path, loads):
    with pytest.raises(ValueError, match="breaking_strength"):
        screen(
            tmp_path,
            curve=WIRE,
            breaking_strength_kN=5000,
            mean_load_ratio=0.3,
            **loads,
        )


@pytest.mark.parametrize(
    "loads", [{"stress_history_MPa": [0, True, 0]}, {"tension_history_kN": "1000"}]
)
def test_history_checks_original_samples(tmp_path, loads):
    with pytest.raises(ValueError, match="history"):
        screen(tmp_path, n_repeats=1000000, **loads)


@pytest.mark.parametrize("bad", [math.nan, None, -100, True])
def test_only_zero_range_has_infinite_life(bad):
    curve = MOORING_CURVES[CHAIN]
    with pytest.raises(ValueError, match="load_range"):
        curve.cycles([1, bad])
    assert math.isinf(curve.cycles([0])[0])


@pytest.mark.parametrize("bad", [-0.1, True, 1, math.nan])
def test_wire_mean_load_domain(bad):
    with pytest.raises(ValueError, match="mean_load_ratio"):
        MOORING_CURVES[WIRE].at_mean_load(bad)


def test_class_d_comparison_names_its_stress_and_environment(tmp_path):
    with pytest.raises(ValueError, match="65 MPa in seawater with cathodic protection"):
        workflow.router(
            {
                "mooring_fatigue": {
                    "dff": 3,
                    "design_life_years": 20,
                    "output_dir": tmp_path,
                    "sn_curve": {"curve": "D", "environment": "seawater_cp"},
                    "lines": [
                        {
                            "material": "CHAIN",
                            "stress_range_bins": [{"range": 25, "cycles": 1}],
                        }
                    ],
                }
            }
        )
    welded = workflow.get_sn_curve("D", "seawater_cp").cycles(25)
    assert welded / MOORING_CURVES[CHAIN].cycles([25])[0] == pytest.approx(
        107.64, abs=0.01
    )


def test_curves_import_without_riser_real_number():
    # Review round 2 point 2: an older main has no riser_fatigue real_number.
    code = (
        "import sys, types\n"
        "import digitalmodel.riser_fatigue.validation as v\n"
        "del v.real_number\n"
        "from digitalmodel.mooring_fatigue.curves import MOORING_CURVES\n"
        "from digitalmodel.mooring_fatigue import workflow\n"
        "print(MOORING_CURVES['DNVGL-OS-E301:studless_chain'].cycles([100])[0])\n"
    )
    out = subprocess.run([sys.executable, "-c", code], capture_output=True, text=True)
    assert out.returncode == 0, out.stderr
    # 6.0e10 / 100^3 = 60,000 cycles.
    assert float(out.stdout) == pytest.approx(60000.0)


@pytest.mark.parametrize("bad", [
    "100", "", None, True, np.bool_(True), np.timedelta64(5, "s"),
    np.datetime64("2026-01-01"), 1 + 0j, math.nan, math.inf, -1,
])
def test_load_range_refuses_unusual_values(bad):
    with pytest.raises(ValueError, match="load_range"):
        MOORING_CURVES[CHAIN].cycles([100, bad])


def test_load_range_accepts_numpy_integers():
    got = MOORING_CURVES[CHAIN].cycles(np.array([100, 0], dtype=np.int32))
    assert got[0] == pytest.approx(60000.0)
    assert math.isinf(got[1])


@pytest.mark.parametrize("bad", ["0.3", np.timedelta64(1, "s"), np.bool_(True), None, 0])
def test_mean_load_ratio_refuses_unusual_values(bad):
    with pytest.raises(ValueError, match="mean_load_ratio"):
        MOORING_CURVES[WIRE].at_mean_load(bad)


@pytest.mark.parametrize("bad", [np.timedelta64(5, "s"), "10", None, np.bool_(False), math.nan])
def test_history_sample_refuses_unusual_values(tmp_path, bad):
    with pytest.raises(ValueError, match="history"):
        screen(tmp_path, n_repeats=1, stress_history_MPa=[10, bad, 10])
