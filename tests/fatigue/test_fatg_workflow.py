"""Workflow (router) tests for the fatg_spectral_fatigue basename."""

import csv
import math

import numpy as np
import pytest
from scipy.integrate import quad
from scipy.interpolate import PchipInterpolator

from digitalmodel.fatg_spectral_fatigue.workflow import (
    _refined_decisions,
    _refined_response,
    router,
)
from digitalmodel.fatigue.fatg import FatgSeaState, fatg_annual_damage

OMEGA = [0.2 + 0.1 * i for i in range(18)]
RAO = [
    120.0, 260.0, 450.0, 700.0, 1050.0, 1500.0,
    2050.0, 2600.0, 2950.0, 3000.0, 2750.0, 2300.0,
    1800.0, 1350.0, 950.0, 620.0, 380.0, 210.0,
]
SCATTER = [
    (3.0, 5.0, 0.55, 0.6, 0.3, 0.1),
    (8.0, 7.0, 0.35, 0.5, 0.35, 0.15),
    (15.0, 9.5, 0.10, 0.4, 0.4, 0.2),
]


def _cfg(tmp_path, **overrides):
    settings = {
        "design_life_years": 20.0,
        "dff": 1.0,
        "sn_curve": "F",
        "member_type": "chord",
        "rao": {
            "omega_rad_per_s": OMEGA,
            "stress_per_wave_height": RAO,
        },
        "sea_states": [
            {
                "hs": hs,
                "tz": tz,
                "occurrence_fraction": occ,
                "spreading": {"p0": p0, "p45": p45, "p90": p90},
            }
            for hs, tz, occ, p0, p45, p90 in SCATTER
        ],
        "output_dir": str(tmp_path / "results"),
    }
    settings.update(overrides)
    return {
        "basename": "fatg_spectral_fatigue",
        "fatg_spectral_fatigue": settings,
        "_config_dir_path": str(tmp_path),
    }


def _library_reference(sn_curve="F", member_type="chord", spreading=True):
    states = [
        FatgSeaState(
            hs=hs,
            tz=tz,
            occurrence=occ,
            spreading=(p0, p45, p90) if spreading else None,
        )
        for hs, tz, occ, p0, p45, p90 in SCATTER
    ]
    return fatg_annual_damage(
        OMEGA, RAO, states, sn_curve=sn_curve, member_type=member_type
    )


def test_router_matches_library(tmp_path):
    cfg = router(_cfg(tmp_path))
    expected = _library_reference()
    result = cfg["fatg_spectral_fatigue"]
    assert result["annual_damage"] == pytest.approx(expected.annual_damage, rel=1e-12)
    assert result["fatigue_life_years"] == pytest.approx(
        expected.fatigue_life_years, rel=1e-12
    )
    assert result["life_used_percent_1yr"] == pytest.approx(
        expected.annual_damage * 100.0, rel=1e-12
    )
    assert result["life_used_percent_10yr"] == pytest.approx(
        expected.annual_damage * 1000.0, rel=1e-12
    )
    per_state = [row["damage_per_year"] for row in result["sea_states"]]
    assert per_state == pytest.approx(
        [item.damage_per_year for item in expected.sea_states], rel=1e-12
    )


def test_router_screening_status(tmp_path):
    # the synthetic deck uses ~3.3 lives per year -> fails a 20-year check
    cfg = router(_cfg(tmp_path))
    assert cfg["fatg_spectral_fatigue"]["screening_status"] == "fail"
    assert cfg["screening_status"] == "fail"
    assert cfg["fatg_spectral_fatigue"]["margin"] < 1.0

    # a much softer RAO passes
    soft = {"omega_rad_per_s": OMEGA, "stress_per_wave_height": [v / 200.0 for v in RAO]}
    cfg = router(_cfg(tmp_path, rao=soft))
    assert cfg["fatg_spectral_fatigue"]["screening_status"] == "pass"
    assert cfg["screening_status"] == "pass"


def test_router_writes_csv_outputs(tmp_path):
    cfg = router(_cfg(tmp_path))
    result = cfg["fatg_spectral_fatigue"]
    results_csv = tmp_path / "results" / "fatg_spectral_fatigue_fatg_spectral_fatigue.csv"
    summary_csv = (
        tmp_path / "results" / "fatg_spectral_fatigue_fatg_spectral_fatigue_summary.csv"
    )
    assert results_csv.exists()
    assert summary_csv.exists()
    with results_csv.open() as stream:
        rows = list(csv.DictReader(stream))
    assert len(rows) == len(SCATTER)
    assert float(rows[0]["significant_stress_range"]) == pytest.approx(
        result["sea_states"][0]["significant_stress_range"]
    )


def test_router_explicit_sn_mapping_equals_named_curve(tmp_path):
    named = router(_cfg(tmp_path))["fatg_spectral_fatigue"]["annual_damage"]
    explicit = router(
        _cfg(tmp_path, sn_curve={"log10_a": 18.2845, "slope": 3.0})
    )["fatg_spectral_fatigue"]["annual_damage"]
    assert explicit == pytest.approx(named, rel=1e-12)


def test_router_uniform_mode_when_spreading_omitted(tmp_path):
    sea_states = [
        {"hs": hs, "tz": tz, "occurrence_fraction": occ}
        for hs, tz, occ, *_ in SCATTER
    ]
    cfg = router(_cfg(tmp_path, sea_states=sea_states, member_type="general"))
    expected = _library_reference(member_type="general", spreading=False)
    assert cfg["fatg_spectral_fatigue"]["annual_damage"] == pytest.approx(
        expected.annual_damage, rel=1e-12
    )


def test_router_rejects_bad_inputs(tmp_path):
    with pytest.raises(ValueError):
        router(_cfg(tmp_path, sn_curve="Z"))
    with pytest.raises(ValueError):
        router(_cfg(tmp_path, sea_states=[]))
    with pytest.raises(ValueError):
        router(_cfg(tmp_path, rao={"omega_rad_per_s": OMEGA}))
    missing_dff = _cfg(tmp_path)
    del missing_dff["fatg_spectral_fatigue"]["dff"]
    with pytest.raises(ValueError):
        router(missing_dff)


def _diagonal(tmp_path, tz=5, omega=(0.5, 1, 1.5), stress=700):
    return _cfg(tmp_path, member_type="diagonal", sea_states=[{"hs": 3, "tz": tz}],
                rao={"omega_rad_per_s": list(omega), "stress_per_wave_height": [stress] * len(omega)})


def test_coarse_grid_cannot_grant_a_pass(tmp_path):
    cfg = _diagonal(tmp_path, 10, [0.3 * i for i in range(1, 11)], 850)
    out = router(cfg)["fatg_spectral_fatigue"]
    # Constant response permits exact integration of the spectrum over [0.3, 3].
    stress = 3 * 850 * math.sqrt(math.exp(-700 / 30**4) - math.exp(-700 / 3**4))
    damage = 31536000 / 10 * stress**3 * (1.271**3 + 0.59**3 + 0.28**3) / 10**18.2845
    assert out["fatigue_life_years"] == pytest.approx(22.0579, abs=0.0001)
    assert out["refined_life_years"] == pytest.approx(1 / damage, rel=1e-4)
    assert cfg["screening_status"] == out["screening_status"] == "not established"
    assert not out["passes"]
    with open(out["summary_csv"], encoding="utf-8") as stream:
        assert next(csv.DictReader(stream))["passes"] == "False"


def test_refinement_must_converge_before_a_pass(tmp_path):
    # Two-point band [0.28, 3] with the spectral peak at 0.389 rad/s: the
    # 16-subdivision grid agrees with the legacy grid within 0.72% but both
    # overstate life; the exact band integral is below the 20-year requirement.
    out = router(_diagonal(tmp_path, 12.5, [0.28, 3.0], 900))["fatg_spectral_fatigue"]
    stress = 3 * 900 * math.sqrt(math.exp(-700 / 37.5**4) - math.exp(-700 / 3.5**4))
    damage = 31536000 / 12.5 * stress**3 * (1.271**3 + 0.59**3 + 0.28**3) / 10**18.2845
    assert 1 / damage == pytest.approx(17.253251, abs=1e-6)
    assert out["fatigue_life_years"] == pytest.approx(21.521724, abs=1e-6)
    assert out["refined_life_years"] == pytest.approx(1 / damage, rel=1e-3)
    assert out["refined_subdivisions"] is not None
    assert out["screening_status"] == "not established"
    assert not out["passes"]


def test_sea_state_errors_cannot_cancel_in_convergence(tmp_path):
    # Two exposed states on the band [0.3, 5.2]. From 16 to 32 subdivisions
    # their damages move from 0.00763027 and 0.04125600 to 0.01334161 and
    # 0.03556656 a year: the total changes by only 0.0448%, but the summed
    # per-state change is 23.3% of the annual damage, so refinement goes on.
    cfg = _diagonal(tmp_path, 12, [0.3, 5.2], 780)
    cfg["fatg_spectral_fatigue"]["sea_states"] = [
        {"hs": 3, "tz": 12, "occurrence_fraction": 0.4},
        {"hs": 3, "tz": 8, "occurrence_fraction": 0.6},
    ]
    out = router(cfg)["fatg_spectral_fatigue"]
    damage = math.fsum(
        occ * 31536000 / tz
        * (3 * 780 * math.sqrt(math.exp(-700 / (tz * 5.2)**4) - math.exp(-700 / (tz * 0.3)**4)))**3
        * (1.271**3 + 0.59**3 + 0.28**3) / 10**18.2845
        for tz, occ in ((12, 0.4), (8, 0.6))
    )
    assert 1 / damage == pytest.approx(19.429516, abs=1e-6)
    assert out["fatigue_life_years"] == pytest.approx(20.467660, abs=1e-6)
    assert out["refined_subdivisions"] == 1024
    assert out["refined_life_years"] == pytest.approx(1 / damage, rel=2e-4)
    assert cfg["screening_status"] == out["screening_status"] == "not established"
    assert not out["passes"]
    with open(out["summary_csv"], encoding="utf-8") as stream:
        assert next(csv.DictReader(stream))["passes"] == "False"


def test_low_occurrence_state_must_converge_before_a_pass(tmp_path):
    # At 64 subdivisions the annual damage changes by only 0.053%, but the
    # 15 s state's damage still changes by 1.93%. Integrate the band exactly
    # for constant stress response to check which side of 20 years governs.
    cfg = _diagonal(tmp_path, 15, [0.3, 7.96], 542.06)
    states = [(15, 0.074), (3, 0.926)]
    cfg["fatg_spectral_fatigue"]["sea_states"] = [
        {"hs": 3, "tz": tz, "occurrence_fraction": occ} for tz, occ in states
    ]
    out = router(cfg)["fatg_spectral_fatigue"]
    damage = math.fsum(
        occ * 31536000 / tz
        * (3 * 542.06 * math.sqrt(math.exp(-700 / (tz * 7.96)**4) - math.exp(-700 / (tz * 0.3)**4)))**3
        * (1.271**3 + 0.59**3 + 0.28**3) / 10**18.2845
        for tz, occ in states
    )
    assert 1 / damage == pytest.approx(19.995492, abs=1e-6)
    assert out["fatigue_life_years"] == pytest.approx(20.061386, abs=1e-6)
    assert out["refined_life_years"] == pytest.approx(1 / damage, rel=1e-5)
    assert out["refined_subdivisions"] == 1024
    assert cfg["screening_status"] == out["screening_status"] == "not established"
    assert not out["passes"]
    with open(out["summary_csv"], encoding="utf-8") as stream:
        assert next(csv.DictReader(stream))["passes"] == "False"


@pytest.mark.parametrize("band, rao, states, required, exact, subdivisions", [
    ((0.318, 7.283), 715.52, ((15, 0.03384), (7.215, 0.96616)), 20, 19.999765399, 512),
    ((0.26, 8.29), np.int32(506), ((15, 0.2085), (2.1, 0.7915)), 20, 19.851286298, None),
    # The grids converge, but this requirement lies within their 0.1% accuracy.
    ((0.318, 7.283), 715.52, ((15, 0.03384), (7.215, 0.96616)), 19.99977, 19.999765399, 512),
    # Both grids initially give a pass within the per-state tolerance.
    ((0.21, 2.48, 3.15), 711.52, ((11, 0.718), (2, 0.282)), 20, 19.999848161, 64),
    ((0.34, 1.12, 1.28), 773.93, ((5, 1),), np.int32(20), 19.996611884, 32),
    # Both grids give a pass, but within their 0.1% accuracy.
    ((0.21, 2.48, 3.15), 711.52, ((11, 0.718), (2, 0.282)), 19.999849, 19.999848161, 64),
])
def test_apparent_grid_agreement_cannot_grant_a_pass(
    tmp_path, band, rao, states, required, exact, subdivisions
):
    # Uniform diagonal F curve. Integrate the normalized spectrum exactly
    # between the band edges, then apply the three legacy stress blocks.
    low, high = band[0], band[-1]
    damage = math.fsum(
        fraction * (365 * 24 * 3600) / tz
        * (3 * float(rao))**3
        * (math.exp(-700 / (tz * high)**4) - math.exp(-700 / (tz * low)**4))**1.5
        * (1.271**3 + 0.59**3 + 0.28**3) / 10**18.2845
        for tz, fraction in states
    )
    assert 1 / damage == pytest.approx(exact, abs=1e-9)
    cfg = _diagonal(tmp_path, omega=band, stress=rao)
    settings = cfg["fatg_spectral_fatigue"]
    settings["design_life_years"] = required
    settings["sea_states"] = [
        {"hs": 3, "tz": tz, "occurrence_fraction": fraction} for tz, fraction in states
    ]
    out = router(cfg)["fatg_spectral_fatigue"]
    assert exact < required < out["fatigue_life_years"]
    assert cfg["screening_status"] == out["screening_status"] == "not established"
    assert not out["passes"]
    assert out["refined_subdivisions"] == subdivisions
    # Converged damage is within the 0.1% accuracy band of the exact integral.
    assert out["refined_life_years"] == pytest.approx(exact, rel=1e-3)
    with open(out["summary_csv"], encoding="utf-8") as stream:
        row = next(csv.DictReader(stream))
    assert row["passes"] == "False"
    assert row["refined_subdivisions"] == str(subdivisions or "")


def test_pass_once_life_clears_integration_accuracy(tmp_path):
    # Same single-state integral as above (exact 19.996611884 years). The
    # 32-step estimate is 20.002006 years, so the accuracy band reaches down to
    # 20.002006 / 1.001 = 19.982023 years: 19.9965 years is not established,
    # 19.97 years passes.
    for required, status in ((19.9965, "not established"), (19.97, "pass")):
        cfg = _diagonal(tmp_path, np.int32(5), [0.34, 1.12, 1.28], 773.93)
        cfg["fatg_spectral_fatigue"]["design_life_years"] = required
        out = router(cfg)["fatg_spectral_fatigue"]
        assert out["refined_subdivisions"] == 32
        assert out["refined_life_years"] == pytest.approx(20.002006, abs=1e-6)
        assert out["refined_life_years"] / 1.001 == pytest.approx(19.982023, abs=1e-6)
        assert out["grid_agrees_within_1pct"]
        assert out["screening_status"] == status
        assert out["passes"] is (status == "pass")


def _exact_band_life(band, rao, states):
    # Constant response: integrate the normalized spectrum exactly between the
    # band edges, then apply the three legacy stress blocks and the F intercept.
    low, high = band[0], band[-1]
    return 1 / math.fsum(
        fraction * (365 * 24 * 3600) / tz
        * (3 * float(rao))**3
        * (math.exp(-700 / (tz * high)**4) - math.exp(-700 / (tz * low)**4))**1.5
        * (1.271**3 + 0.59**3 + 0.28**3) / 10**18.2845
        for tz, fraction in states
    )


def _uniform_diagonal(tmp_path, band, rao, states):
    cfg = _diagonal(tmp_path, omega=band, stress=rao)
    cfg["fatg_spectral_fatigue"]["sea_states"] = [
        {"hs": 3, "tz": tz, "occurrence_fraction": fraction} for tz, fraction in states
    ]
    return cfg


def test_near_limit_life_within_integration_accuracy_is_not_a_pass(tmp_path):
    # Review round 4, point 1. Both grids agree at 32 steps on 20.000004 years,
    # but the exact band integral gives 19.999997 years: the life decision lies
    # inside the 0.1% integration accuracy, so the pass is withheld.
    band, rao, states = (0.652, 0.994, 1.710), 683.556, ((5.5, 1),)
    exact = _exact_band_life(band, rao, states)
    assert exact == pytest.approx(19.999997226, abs=1e-9)
    cfg = _uniform_diagonal(tmp_path, band, rao, states)
    out = router(cfg)["fatg_spectral_fatigue"]
    assert out["fatigue_life_years"] == pytest.approx(20.169536951, abs=1e-8)
    assert out["refined_life_years"] == pytest.approx(exact, rel=1e-6)
    assert cfg["screening_status"] == out["screening_status"] == "not established"
    assert not out["passes"]
    with open(out["summary_csv"], encoding="utf-8") as stream:
        assert next(csv.DictReader(stream))["passes"] == "False"


def test_legacy_agreement_within_integration_accuracy_is_not_a_pass(tmp_path):
    # Review round 4, point 2. The exact legacy damage discrepancy is 1.000651%,
    # but the 64-step estimate gives 0.999635%: the 1% decision lies inside the
    # 0.1% integration accuracy, so agreement and the pass are withheld.
    band, rao, states = (0.5, 3.475), 600, ((9.7, 0.2001), (4.62, 0.7999))
    exact = _exact_band_life(band, rao, states)
    assert exact == pytest.approx(25.089502153, abs=1e-9)
    cfg = _uniform_diagonal(tmp_path, band, rao, states)
    out = router(cfg)["fatg_spectral_fatigue"]
    assert out["fatigue_life_years"] == pytest.approx(25.343098131, abs=1e-8)
    assert exact / out["fatigue_life_years"] == pytest.approx(1 - 0.01000651, abs=1e-8)
    assert out["refined_life_years"] == pytest.approx(exact, rel=2e-5)
    assert out["grid_agrees_within_1pct"] is False
    assert cfg["screening_status"] == out["screening_status"] == "not established"
    assert not out["passes"]
    with open(out["summary_csv"], encoding="utf-8") as stream:
        row = next(csv.DictReader(stream))
    assert row["passes"] == row["grid_agrees_within_1pct"] == "False"


def test_refined_decisions_use_the_accuracy_band():
    # Refined damage 1/20 a year: the band edges are 0.04995 and 0.05005, so
    # life clears 20 / 1.001 = 19.98002 years but not 19.99 years. Legacy
    # damage 0.0505 differs from the upper edge by 0.8991%, from the lower by
    # 1.1011%.
    assert _refined_decisions(0.05, np.float64(0.05), 20 / 1.001) == (True, True)
    assert _refined_decisions(np.int32(0), 0.05, 19.99) == (False, False)
    assert _refined_decisions(0.0505, 0.05, 1) == (False, True)
    assert _refined_decisions(0.0504, 0.05, 1) == (True, True)


@pytest.mark.parametrize("args, error", [
    ((math.nan, 0.05, 20), ValueError),
    ((0.05, math.inf, 20), ValueError),
    ((0.05, 0, 20), ValueError),
    ((-0.05, 0.05, 20), ValueError),
    ((True, 0.05, 20), TypeError),
    ((0.05, np.bool_(True), 20), TypeError),
    ((0.05, 0.05, np.timedelta64(20)), TypeError),
    ((0.05, 0.05, None), TypeError),
    ((0.05, 0.05, 20j), TypeError),
    ((0.05, 0.05, "20"), TypeError),
    ((0.05, 0.05, np.ma.masked), TypeError),
])
def test_refined_decisions_refuse_invalid_inputs(args, error):
    with pytest.raises(error):
        _refined_decisions(*args)


@pytest.mark.parametrize("omega, stress, count", [
    ([True, 2], [1, 2], 16),
    ([1, 2], [np.bool_(True), 2], 16),
    ([1, 2], np.ma.array([1, 2], mask=True), 16),
    ([1, 2], [1, np.timedelta64(3, "s")], 16),
    ([1, 2], [1, 2], True),
])
def test_refinement_refuses_hidden_values(omega, stress, count):
    with pytest.raises((TypeError, ValueError)):
        _refined_response(omega, stress, count)


def test_time_delta_is_not_an_occurrence_fraction(tmp_path):
    cfg = _diagonal(tmp_path)
    cfg["fatg_spectral_fatigue"]["sea_states"][0]["occurrence_fraction"] = np.timedelta64(1)
    with pytest.raises(ValueError, match="occurrence_fraction"):
        router(cfg)


@pytest.mark.parametrize("cast", [float, np.int32])
def test_supplied_zero_endpoint_is_kept(tmp_path, cast):
    # PCHIP gives -4.5e-14 at a supplied final zero; that must not be refused.
    cfg = _cfg(tmp_path, member_type="diagonal", sea_states=[{"hs": 3, "tz": 5}],
               rao={"omega_rad_per_s": [0.2, 0.6, 1.0, 1.4],
                    "stress_per_wave_height": [cast(v) for v in (2100, 1400, 700, 0)]})
    out = router(cfg)["fatg_spectral_fatigue"]
    assert out["fatigue_life_years"] == pytest.approx(31.023366, abs=1e-6)
    # Independent check: adaptive quadrature of PCHIP(RAO)^2 x spectrum,
    # scaled by the closed form for a unit RAO over [0.2, 1.4].
    shape = PchipInterpolator([0.2, 0.6, 1.0, 1.4], [2100, 1400, 700, 0])
    c = 700 / 5**4
    m = sum(quad(lambda w: shape(w)**2 * w**-5 * math.exp(-c / w**4), a, b,
                 epsabs=0, epsrel=1e-12)[0] for a, b in ((0.2, 0.6), (0.6, 1), (1, 1.4)))
    unit = (math.exp(-c / 1.4**4) - math.exp(-c / 0.2**4)) / (4 * c)
    stress = 3 * math.sqrt(4 * c * unit) * math.sqrt(m / unit)
    damage = 31536000 / 5 * stress**3 * (1.271**3 + 0.59**3 + 0.28**3) / 10**18.2845
    assert 1 / damage == pytest.approx(22.429119, abs=1e-6)
    assert out["refined_life_years"] == pytest.approx(1 / damage, rel=1e-3)
    assert out["screening_status"] == "not established"


def test_refined_response_keeps_supplied_ordinates():
    omega, stress = [0.2, 0.6, 1.0, 1.4], [2100.0, 1400.0, 700.0, 0.0]
    grid, values = _refined_response(omega, stress, 16)
    assert len(grid) == len(values) == 3 * 16 + 1
    assert grid[::16] == omega and values[::16] == stress
    assert min(values) == 0.0


@pytest.mark.parametrize("bad", [np.timedelta64(3), np.bool_(True), np.nan, None, "1", 1j])
def test_rao_refuses_non_real_ordinates(tmp_path, bad):
    cfg = _diagonal(tmp_path)
    cfg["fatg_spectral_fatigue"]["rao"]["stress_per_wave_height"][2] = bad
    with pytest.raises(ValueError, match="stress_per_wave_height"):
        router(cfg)


def test_grid_must_cover_exposed_spectral_peak(tmp_path):
    with pytest.raises(ValueError, match="spectral peak"):
        router(_diagonal(tmp_path, 2.5, [0.06 + 0.02 * i for i in range(18)]))


@pytest.mark.parametrize("field, value", [
    ("dff", 0.5), ("design_life_years", True), ("hs", True), ("slope", True),
    ("slope", None), ("stress_per_wave_height", False), ("omega_rad_per_s", True),
    ("p0", True), ("p0", "1"),
])
def test_invalid_inputs_cannot_grant_a_pass(tmp_path, field, value):
    cfg = _diagonal(tmp_path)
    settings = cfg["fatg_spectral_fatigue"]
    state = settings["sea_states"][0]
    if field == "p0":
        state["spreading"] = {"p0": value, "p45": 0, "p90": 0}
    elif field == "slope":
        settings["sn_curve"] = {"log10_a": 18.2845, "slope": value}
    elif field in settings["rao"]:
        settings["rao"][field][1] = value
    elif field == "hs":
        state[field] = value
    else:
        settings[field] = value
    with pytest.raises(ValueError, match="design fatigue factor" if field == "dff" else field):
        router(cfg)


def test_engine_registers_basename():
    """The engine dispatch table includes basename fatg_spectral_fatigue.

    Checked against the source file (not an engine import) to keep this
    test lightweight; the router itself is exercised above.
    """
    import importlib.util
    from pathlib import Path

    spec = importlib.util.find_spec("digitalmodel.engine")
    source = Path(spec.origin).read_text(encoding="utf-8", errors="ignore")
    assert 'basename == "fatg_spectral_fatigue"' in source
    assert "from digitalmodel.fatg_spectral_fatigue.workflow import" in source
