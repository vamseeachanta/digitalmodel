"""Mooring fatigue uses chain and wire rope curves, not welded-detail ones (#5101).

Reference case: 84 mm studless R4 chain, tension range 10% of its breaking load.
R4 strength 0.0274 d^2 (44 - 0.08 d) = 7,208 kN (DNVGL-OS-E302, Table 1), so the
range is 720.8 kN; nominal area 2 x pi x 84^2 / 4 = 11,084 mm2 gives 65.0 MPa.
"""

import math

import pytest

from digitalmodel.mooring_fatigue.curves import MOORING_CURVES, orq_breaking_strength_kN
from digitalmodel.mooring_fatigue.workflow import router

D_MM = 84.0
R4_STRENGTH_KN = 0.0274 * D_MM**2 * (44.0 - 0.08 * D_MM)
RANGE_KN = 0.1 * R4_STRENGTH_KN
AREA_MM2 = 2.0 * math.pi * D_MM**2 / 4.0
E301 = {"curve": "DNVGL-OS-E301:studless_chain"}
API = {"curve": "API-RP-2SK:studless_chain"}
CLASS_D = {"curve": "D", "environment": "seawater_cp"}


def _run(tmp_path, sn_curve, **line):
    base = {"id": "L1", "material": "CHAIN", "area_mm2": AREA_MM2,
            "tension_range_bins": [{"tension_range_kN": RANGE_KN, "n_cycles": 1.0e4}]}
    line = {key: value for key, value in {**base, **line}.items() if value is not None}
    return router({"mooring_fatigue": {
        "design_life_years": 1.0, "dff": 1.0, "output_dir": str(tmp_path / "results"),
        "sn_curve": sn_curve, "lines": [line]}})["mooring_fatigue"]


def _cycles(result):
    return 1.0e4 / result["governing_damage"]


@pytest.mark.parametrize("curve, line, expected", [
    # N = 6.0e10 / 65.03^3
    ("DNVGL-OS-E301:studless_chain", {}, 218_200),
    ("DNVGL-OS-E301:stud_chain", {}, 436_400),
    # ORQ strength 5,550 kN, R = 0.1299, N = 316 / R^3
    ("API-RP-2SK:studless_chain", {"diameter_mm": D_MM}, 144_300),
    ("API-RP-2SK:stud_chain", {"diameter_mm": D_MM}, 456_700),
])
def test_reference_case_matches_code(tmp_path, curve, line, expected):
    result = _run(tmp_path, {"curve": curve}, **line)
    assert _cycles(result) == pytest.approx(expected, rel=5e-4)


def test_class_d_overstates_chain_life_16_times(tmp_path):
    welded = _run(tmp_path, {**CLASS_D, "welded_detail_override": "comparison"})
    # 65.03 MPa is below the D (CP) knee, 83.43 MPa: Table 2-2 gives
    # 10^(15.606 - 5 log10(65.03)) = 3.471e6. Before #5433 the pyLife curve
    # rebuilt log a2 from the knee and gave 3.476e6 (0.1536 % longer).
    assert _cycles(welded) == pytest.approx(3_471_100, rel=5e-4)
    assert _cycles(welded) / _cycles(_run(tmp_path, E301)) == pytest.approx(15.9, abs=0.1)


@pytest.mark.parametrize("material", ["CHAIN", "STEEL-WIRE"])
@pytest.mark.parametrize("override", [None, "", "  ", True])
def test_welded_detail_class_is_refused(tmp_path, material, override):
    with pytest.raises(ValueError, match="welded.detail"):
        _run(tmp_path, {**CLASS_D, "welded_detail_override": override}, material=material)
    assert not (tmp_path / "results").exists()


def test_override_is_shown_in_the_result(tmp_path):
    reason = "long-term mooring shackle, FE stress at the hot spot"
    result = _run(tmp_path, {**CLASS_D, "welded_detail_override": reason})
    assert result["sn_curve"]["welded_detail_override"] == reason
    assert result["lines"][0]["welded_detail_override"] == reason
    assert len(result["warnings"]) == 1 and reason in result["warnings"][0]
    assert _run(tmp_path, E301)["warnings"] == []


def test_result_states_edition_and_clause(tmp_path):
    dnv = _run(tmp_path, E301)["sn_curve"]
    assert (dnv["standard"], dnv["edition"]) == ("DNVGL-OS-E301", "2018-07")
    assert "Table 4" in dnv["clause"]
    api = _run(tmp_path, API, diameter_mm=D_MM)["sn_curve"]
    assert (api["standard"], api["clause"]) == ("API RP 2SK", "6.2.1, Table 3")
    assert api["reference_strength_kN"] == pytest.approx(5550.0, abs=1.0)


@pytest.mark.parametrize("material, curve", [
    ("CHAIN", "DNVGL-OS-E301:spiral_rope"),
    ("STEEL-WIRE", "DNVGL-OS-E301:studless_chain"),
])
def test_curve_must_match_the_component(tmp_path, material, curve):
    with pytest.raises(ValueError, match="is for"):
        _run(tmp_path, {"curve": curve}, material=material)


def test_curve_environment_is_fixed(tmp_path):
    with pytest.raises(ValueError, match="applies to environment seawater"):
        _run(tmp_path, {**E301, "environment": "air"})


@pytest.mark.parametrize("line", [
    {},
    {"breaking_strength_kN": R4_STRENGTH_KN},  # the chain's own strength: life 2.2 times too long
    {"diameter_mm": D_MM, "orq_breaking_strength_kN": 5550.0},
])
def test_api_chain_needs_the_orq_strength(tmp_path, line):
    with pytest.raises(ValueError, match="orq_breaking_strength_kN or diameter_mm"):
        _run(tmp_path, API, **line)


def test_api_curve_refuses_stress_input(tmp_path):
    with pytest.raises(ValueError, match="tension-ratio curve"):
        _run(tmp_path, API, diameter_mm=D_MM, tension_range_bins=None,
             stress_range_bins=[{"stress_range_MPa": 65.0, "n_cycles": 1.0}])


def test_api_tension_history_matches_bins(tmp_path):
    history = _run(tmp_path, API, diameter_mm=D_MM, tension_range_bins=None, n_bins=1,
                   tension_history_kN=[0.0, RANGE_KN, 0.0], n_repeats=1.0e4)
    assert history["governing_damage"] > 0.0
    with pytest.raises(ValueError, match="finite"):
        _run(tmp_path, API, diameter_mm=D_MM, tension_range_bins=None,
             tension_history_kN=[0.0, math.nan, 0.0], n_repeats=1.0)


@pytest.mark.parametrize("curve, m, log_k", [
    ("API-RP-2SK:stranded_rope", 4.09, 3.20 - 2.79 * 0.3),
    ("API-RP-2SK:spiral_rope", 5.05, 3.25 - 3.43 * 0.3),
])
def test_api_wire_rope_mean_load(tmp_path, curve, m, log_k):
    line = {"material": "STEEL-WIRE", "breaking_strength_kN": 10.0 * RANGE_KN}
    result = _run(tmp_path, {"curve": curve}, mean_load_ratio=0.3, **line)
    assert _cycles(result) == pytest.approx(10**log_k * 0.1**-m, rel=1e-9)
    assert result["lines"][0]["mean_load_ratio"] == 0.3
    with pytest.raises(ValueError, match="mean_load_ratio is required"):
        _run(tmp_path, {"curve": curve}, **line)
    with pytest.raises(ValueError, match="below 1"):
        _run(tmp_path, {"curve": curve}, mean_load_ratio=1.0, **line)


def test_each_line_may_have_its_own_curve(tmp_path):
    bins = [{"tension_range_kN": 300.0, "n_cycles": 1.0e4}]
    result = router({"mooring_fatigue": {
        "design_life_years": 1.0, "dff": 1.0, "output_dir": str(tmp_path), "lines": [
            {"id": "c", "material": "CHAIN", "area_mm2": 8000.0, "sn_curve": E301,
             "tension_range_bins": bins},
            {"id": "w", "material": "STEEL-WIRE", "area_mm2": 5000.0,
             "sn_curve": {"curve": "DNVGL-OS-E301:spiral_rope"}, "tension_range_bins": bins},
        ]}})["mooring_fatigue"]
    damage = {line["line_id"]: line["total_damage"] for line in result["lines"]}
    assert damage["c"] == pytest.approx(1.0e4 * 37.5**3 / 6.0e10)
    assert damage["w"] == pytest.approx(1.0e4 * 60.0**4.8 / 1.7e17)


def test_curve_constants_match_the_published_tables():
    e301 = {key.split(":")[1]: (c.intercept, c.m) for key, c in MOORING_CURVES.items()
            if c.standard == "DNVGL-OS-E301"}
    assert e301 == {"stud_chain": (1.2e11, 3.0), "studless_chain": (6.0e10, 3.0),
                    "stranded_rope": (3.4e14, 4.0), "spiral_rope": (1.7e17, 4.8)}
    assert orq_breaking_strength_kN(D_MM) == pytest.approx(5550.0, abs=1.0)
    for bad in (0.0, -1.0, math.nan, math.inf, 600.0, True):
        with pytest.raises(ValueError):
            orq_breaking_strength_kN(bad)
