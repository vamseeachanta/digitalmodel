"""Mudmat V-H envelope against groundhog 0.15.0 (API RP 2GEO forms) (#7319).

Reference values: tests/geotechnical/fixtures/mudmat_groundhog_envelope_7319.json,
written by scripts/benchmark/groundhog_mudmat_envelope_7319.py from groundhog
0.15.0 ``verticalcapacity_undrained_api`` and ``slidingcapacity_undrained_api``.
groundhog is a second implementation of the same equations, so agreement checks
the wiring of ``vh_envelope`` (root search, effective area, skirt term); it is
not a validation of the method against tests or the standard.
"""
import json
from pathlib import Path

import pytest

from digitalmodel.geotechnical.mudmat_vhm import vh_envelope

FIXTURE = Path(__file__).parent / "fixtures" / "mudmat_groundhog_envelope_7319.json"
CASES = json.loads(FIXTURE.read_text())["cases"]


def _inputs(case):
    base = {k: case[k] for k in ("width_b_m", "length_l_m", "embedment_depth_m")}
    if case["skirt"]:
        base["skirt_side_resistance"] = True
    soil = {"condition": "undrained", "su_mudline_kpa": case["su_mudline_kpa"],
            "su_gradient_kpa_per_m": case["su_gradient_kpa_per_m"]}
    return base, soil


@pytest.mark.parametrize("case", CASES, ids=[c["name"] for c in CASES])
def test_envelope_matches_groundhog_vertical_capacity(case):
    base, soil = _inputs(case)
    points = vh_envelope(base, soil, moment_knm=case["moment_knm"], n_points=6)
    for point, ref in zip(points, case["points"]):
        assert point["horizontal_kn"] == pytest.approx(ref["horizontal_kn"], rel=1e-9)
        assert point["vertical_kn"] == pytest.approx(ref["groundhog_vertical_capacity_kn"], rel=1e-6)


def test_spot_value_surface_base_no_horizontal_load():
    # 6 m x 10 m surface base, su = 5 + 1.5 z kPa: groundhog 0.15.0 gives 2133.19 kN.
    ref = next(c for c in CASES if c["name"] == "surface-6x10")["points"][0]
    assert ref["groundhog_vertical_capacity_kn"] == pytest.approx(2133.19, abs=0.01)


def test_sliding_limit_under_moment_is_effective_area_only():
    # Under a moment, vh_envelope limits sliding to A' su_base (effective area);
    # groundhog's API RP 2GEO sliding uses the full base area (288 kN here).
    # The governing API RP 2GEO clause is not established, so the difference is recorded.
    case = next(c for c in CASES if c["name"] == "skirted-4x8-d0.5-moment")
    base, soil = _inputs(case)
    h_max = vh_envelope(base, soil, moment_knm=case["moment_knm"], n_points=6)[-1]["horizontal_kn"]
    assert case["points"][0]["groundhog_sliding_full_area_kn"] == pytest.approx(288.0)
    assert h_max < 288.0


def test_live_groundhog_parity_when_installed():
    capacity = pytest.importorskip("groundhog.shallowfoundations.capacity")
    case = next(c for c in CASES if c["name"] == "skirted-6x10-d1")
    depth = case["embedment_depth_m"]
    ref = case["points"][2]
    out = capacity.verticalcapacity_undrained_api(
        effective_length=10.0, effective_width=6.0, su_base=5.0 + 1.5 * depth,
        su_increase=1.5, su_above_base=5.0 + 0.75 * depth, base_depth=depth,
        horizontal_load=ref["horizontal_kn"], roughness_factor=0.67)
    assert out["vertical_capacity [kN]"] == pytest.approx(ref["groundhog_vertical_capacity_kn"], rel=1e-9)
