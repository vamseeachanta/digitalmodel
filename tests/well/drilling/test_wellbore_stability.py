# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Independent references and screening regressions; see workflow README citations."""

import json
import math
import subprocess
import sys
from dataclasses import asdict, replace
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.well.drilling.wellbore_stability import (
    StabilityInput,
    _band,
    failure_margin,
    kirsch_wall,
    pressure_bounds,
    run_workflow,
    stress_in_well_axes,
)


def reference(**changes):
    # Sv and nu are explicit completion assumptions: the text's 2D problems
    # omit them. They preserve the published collapse-sector ordering and
    # the minimum hoop stress at tensile initiation.
    return replace(
        StabilityInput(
            sv_psi=7000,
            shmax_psi=6300,
            shmin_psi=4300,
            shmax_azimuth_deg=0,
            pore_pressure_psi=3080,
            ucs_psi=3500,
            friction_angle_deg=math.degrees(math.atan(0.6)),
            poisson_ratio=0.25,
            tensile_strength_psi=800,
            inclination_deg=0,
            azimuth_deg=0,
        ),
        **changes,
    )


def test_textbook_problem_6_1_collapse():
    # Introduction to Energy Geomechanics (2024-08-28), web p. node46,
    # §6.3 Problem 6.1: published rounded result 4279 psi. Tolerance 2 psi.
    out = pressure_bounds(reference())
    assert out["collapse"]["pressure_psi"] == pytest.approx(4279, abs=2)


def test_textbook_problem_6_3_fracture():
    # Same text, web p. node47, §6.4 Problem 6.3: 4320 psi. Tolerance 0.01 psi.
    out = pressure_bounds(reference())
    assert out["fracture_initiation"]["pressure_psi"] == pytest.approx(4320, abs=0.01)


def test_crossing_shear_bounds_do_not_hide_textbook_collapse_or_claim_window():
    # The textbook evaluates the collapse-prone hoop/radial sector. The full
    # tensor also finds renewed shear at the opposite sector before that bound.
    out = pressure_bounds(reference())
    assert out["collapse"]["pressure_psi"] == pytest.approx(4279, abs=2)
    # At theta=0, hoop=440-dP and axial=2920 psi. At recurrent shear,
    # UCS + q*hoop = axial; axial is now the major principal stress.
    q = (math.sqrt(1 + 0.6**2) + 0.6) ** 2
    assert out["shear_upper"]["pressure_psi"] == pytest.approx(
        3080 + 440 + (3500 - 2920) / q, abs=1e-6
    )
    assert out["shear_upper"]["pressure_psi"] < out["collapse"]["pressure_psi"]
    assert not out["feasible"]


def test_vertical_isotropic_closed_forms():
    case = reference(
        shmax_psi=5000, shmin_psi=5000, sv_psi=6000, ucs_psi=2000, friction_angle_deg=30
    )
    bounds = pressure_bounds(case)
    assert bounds["collapse"]["pressure_psi"] == pytest.approx(3540, abs=0.01)
    assert bounds["fracture_initiation"]["pressure_psi"] == pytest.approx(
        7720, abs=0.01
    )
    wall = kirsch_wall(case, 4000, np.array([0, 47, 90]))
    assert wall["radial_psi"] == pytest.approx([920] * 3)
    assert wall["hoop_psi"] == pytest.approx([2920] * 3)
    assert wall["axial_psi"] == pytest.approx([2920] * 3)


def test_rotation_preserves_invariants_and_horizontal_axis_mapping():
    case = reference(inclination_deg=63, azimuth_deg=29, shmax_azimuth_deg=71)
    tensor = stress_in_well_axes(case)
    assert np.linalg.eigvalsh(tensor) == pytest.approx([4300, 6300, 7000])
    assert tensor == pytest.approx(tensor.T)
    horizontal = stress_in_well_axes(reference(inclination_deg=90))
    assert np.diag(horizontal) == pytest.approx([7000, 4300, 6300])


def test_deviated_45_degree_hand_calculation():
    # Rotation at 45 deg gives Sxx=Szz=6650, Sxz=-350, Syy=4300.
    # At theta=90: effective hoop=9490-920, axial=3570+1175,
    # hoop-axial shear=-2*Sxz=700. Independent arithmetic oracle.
    wall = kirsch_wall(reference(inclination_deg=45), 4000, [90])
    assert wall["hoop_psi"][0] == pytest.approx(8570)
    assert wall["axial_psi"][0] == pytest.approx(4745)
    assert wall["hoop_axial_shear_psi"][0] == pytest.approx(700)
    assert wall["radial_psi"][0] == pytest.approx(920)


def test_high_pressure_shear_reversal_is_a_separate_upper_bound():
    case = reference(
        shmax_psi=5000, shmin_psi=5000, sv_psi=6000, ucs_psi=2000, friction_angle_deg=30
    )
    out = pressure_bounds(case)
    assert out["shear_upper"]["pressure_psi"] == pytest.approx(6460, abs=0.01)
    assert out["stable_pressure_intervals_psi"][0] == pytest.approx(
        [3540, 6460], abs=0.01
    )


def test_deviated_planted_defect_and_nonzero_axial_shear():
    case = reference(inclination_deg=60, azimuth_deg=35)
    wall = kirsch_wall(case, 4000, np.array([0, 37, 90]))
    assert np.max(np.abs(wall["hoop_axial_shear_psi"])) > 100
    # Eigenvalues independently assembled from the wall tensor.
    for j in range(3):
        matrix = [
            [wall["radial_psi"][j], 0, 0],
            [0, wall["hoop_psi"][j], wall["hoop_axial_shear_psi"][j]],
            [0, wall["hoop_axial_shear_psi"][j], wall["axial_psi"][j]],
        ]
        assert wall["principal_psi"][j] == pytest.approx(
            np.linalg.eigvalsh(matrix)[::-1]
        )
    tilted = pressure_bounds(case)
    assert abs(tilted["fracture_initiation"]["pressure_psi"] - 4320) > 100
    assert tilted["collapse"] != pressure_bounds(reference())["collapse"]


def test_azimuth_reference_invariance():
    a = pressure_bounds(reference(inclination_deg=45, azimuth_deg=33))
    b = pressure_bounds(
        reference(inclination_deg=45, azimuth_deg=113, shmax_azimuth_deg=80)
    )
    for key in ("collapse", "fracture_initiation"):
        assert a[key]["pressure_psi"] == pytest.approx(b[key]["pressure_psi"], abs=0.01)


def test_allowed_breakout_width_matches_vertical_edge_formula():
    case = reference()
    q = (1 + math.sin(math.radians(case.friction_angle_deg))) / (
        1 - math.sin(math.radians(case.friction_angle_deg))
    )
    expected = 3080 + (4440 + 4000 * math.cos(math.radians(30)) - 3500) / (1 + q)
    bounds = pressure_bounds(case, allowed_breakout_width_deg=30, angular_samples=720)
    # Half-degree width discretization; pressure error < 6 psi here.
    assert bounds["collapse"]["pressure_psi"] == pytest.approx(expected, abs=6)
    assert bounds["collapse"]["pressure_psi"] < 4279


def test_mogi_coefficients_reproduce_uniaxial_and_triaxial_strength():
    case = reference()
    q = (math.sqrt(1 + 0.6**2) + 0.6) ** 2
    principal = np.array([[3500, 0, 0], [3500 + q * 500, 500, 500]])
    assert failure_margin(case, principal, "mohr_coulomb") == pytest.approx(
        [0, 0], abs=1e-10
    )
    assert failure_margin(case, principal, "mogi_coulomb") == pytest.approx(
        [0, 0], abs=1e-10
    )
    assert np.isfinite(
        pressure_bounds(case, criterion="mogi_coulomb")["collapse"]["pressure_psi"]
    )


def test_no_window_is_explicit_and_json_safe():
    bounds = pressure_bounds(reference(ucs_psi=1))
    assert bounds["collapse"]["pressure_psi"] is None
    assert bounds["collapse"]["numerical_status"] == "NO_FEASIBLE_SAMPLED_PRESSURE"
    assert not bounds["feasible"]
    json.dumps(bounds, allow_nan=False)


def test_already_tensile_and_stable_at_pore():
    assert (
        pressure_bounds(reference(shmax_psi=14000))["fracture_initiation"][
            "numerical_status"
        ]
        == "ALREADY_TENSILE_AT_ZERO"
    )
    out = pressure_bounds(reference(ucs_psi=15000))
    assert out["collapse"]["pressure_psi"] == 3080
    assert out["collapse"]["numerical_status"] == "FLOOR_AT_PORE_PRESSURE"
    assert (
        out["shear_upper"]["numerical_status"]
        == "NO_SHEAR_RECURRENCE_BEFORE_TENSILE_CEILING"
    )


@pytest.mark.parametrize(
    "changes",
    [
        {"pore_pressure_psi": float("nan")},
        {"poisson_ratio": 0.5},
        {"friction_angle_deg": 90},
        {"friction_angle_deg": 89.9999999},
        {"inclination_deg": -1},
        {"shmax_psi": 4000},
        {"tensile_strength_psi": -1},
        {"ucs_psi": 0},
    ],
)
def test_bad_physical_inputs_rejected(changes):
    with pytest.raises(ValueError):
        reference(**changes)


@pytest.mark.parametrize(
    "kwargs",
    [
        {"criterion": "unknown"},
        {"angular_samples": 7},
        {"pressure_samples": 2},
        {"angular_samples": True},
        {"pressure_samples": True},
        {"angular_samples": 360.0},
        {"pressure_samples": np.float64(129)},
        {"angular_samples": float("nan")},
        {"angular_samples": np.int32(7)},
        {"allowed_breakout_width_deg": 61},
        {"allowed_breakout_width_deg": float("nan")},
    ],
)
def test_bad_search_controls_rejected(kwargs):
    with pytest.raises(ValueError):
        pressure_bounds(reference(), **kwargs)


@pytest.mark.parametrize("np_int", [np.int64, np.int32])
def test_numpy_integer_sample_counts_match_python_ints(np_int):
    # Issue 6342: counts read from arrays arrive as NumPy integers.
    expected = pressure_bounds(reference())
    out = pressure_bounds(
        reference(), angular_samples=np_int(360), pressure_samples=np_int(129)
    )
    assert out == expected
    assert type(out["resolution"]["pressure_samples"]) is int
    json.dumps(out)


INPUT = Path(__file__).parents[3] / "examples/workflows/wellbore-stability/input.yml"


def test_workflow_four_curves_bands_polar_and_validation_labels(tmp_path):
    cfg = yaml.safe_load(INPUT.read_text())
    cfg["ensemble"]["samples"] = 16
    a = run_workflow(cfg, tmp_path)
    b = run_workflow(cfg, tmp_path / "repeat")
    assert a == b
    assert a["validation_status"] == "NOT_VALIDATED"
    assert a["not_covered"]
    assert a["model"]["validation_status"] == "NOT_VALIDATED"
    assert a["model"]["biot_coefficient"] == 1.0
    assert a["model"]["stress_sign"] == "compression positive"
    assert a["model"]["units"]["pressure"] == "psi"
    assert len(a["window"]) == len(cfg["profile"])
    for row in a["window"]:
        assert (
            row["curves"]["collapse"]["bias_direction"] == "none (all draws resolved)"
        )
        assert set(row["curves"]) == {
            "pore",
            "collapse",
            "fracture_initiation",
            "minimum_horizontal_stress",
        }
        for band in row["curves"].values():
            assert band["validation_status"] == "NOT_VALIDATED"
            if band["p50_psi"] is not None:
                assert band["p10_psi"] <= band["p50_psi"] <= band["p90_psi"]
                assert band["p50_emw_ppg"] == pytest.approx(
                    band["p50_psi"] / (0.052 * row["tvd_ft"])
                )
        floor = max(
            row["curves"]["pore"]["p90_psi"], row["curves"]["collapse"]["p90_psi"]
        )
        assert row["conservative_window"]["low_psi"] == floor
    assert len(a["polar"]) == len(cfg["polar"]["inclinations_deg"]) * len(
        cfg["polar"]["azimuths_deg"]
    )
    assert all(row["validation_status"] == "NOT_VALIDATED" for row in a["polar"])
    assert json.loads((tmp_path / "summary.json").read_text()) == a
    assert json.loads((tmp_path / "polar.json").read_text()) == a["polar"]


def test_uncertainty_does_not_discard_failed_draws(tmp_path):
    cfg = yaml.safe_load(INPUT.read_text())
    cfg["profile"] = [cfg["profile"][0]]
    cfg["profile"][0]["ucs_psi"] = 1
    cfg["ensemble"] = {"samples": 8, "seed": 4, "sigma": {}}
    out = run_workflow(cfg, tmp_path)
    row = out["window"][0]
    assert row["curves"]["collapse"]["p50_psi"] is None
    assert row["failed_draws"] == 8
    assert row["conservative_window"]["feasible"] is False


def test_partially_unresolved_ensemble_without_limit_is_indeterminate(tmp_path):
    cfg = yaml.safe_load(INPUT.read_text())
    cfg["profile"] = [cfg["profile"][0]]
    cfg["profile"][0]["ucs_psi"] = 3400
    cfg["ensemble"] = {"samples": 16, "seed": 4, "sigma": {"ucs_psi": 200}}
    row = run_workflow(cfg, tmp_path)["window"][0]
    assert 0 < row["failed_draws"] < 16
    assert row["curves"]["collapse"]["p50_psi"] is None
    assert row["curves"]["collapse"]["numerical_status"] == "INDETERMINATE"
    assert row["curves"]["collapse"]["unresolved_fraction_check"] == "NOT_EVALUATED"
    assert row["curves"]["fracture_initiation"]["p50_psi"] == pytest.approx(4320)
    assert row["conservative_window"]["feasible"] is False


@pytest.mark.parametrize(
    "values, limit, expected, status",
    [
        ([100, 150, 200], None, [110, 150, 190], "ALL_DRAWS_RESOLVED"),
        ([100, None, 150, 200], 0.25, [110, 150, 190], "RESOLVED_DRAWS_ONLY"),
        ([100, None, 150, 200], 0.2, [None] * 3, "INDETERMINATE"),
        ([100, None, 150, 200], None, [None] * 3, "INDETERMINATE"),
        ([None] * 4, 1, [None] * 3, "INDETERMINATE"),
        ([150, None], 0.5, [150] * 3, "RESOLVED_DRAWS_ONLY"),
        ([150, None], 0, [None] * 3, "INDETERMINATE"),
    ],
)
def test_resolved_draw_band_hand_calculation(values, limit, expected, status):
    """Synthetic arithmetic oracle; no engineering acceptance limit is assumed.

    Sample Quantiles in Statistical Packages (1996), eq. (1), Definition 7:
    for sorted [100, 150, 200], zero-based h=(n-1)*p is 0.2, 1, 1.8;
    linear interpolation gives 110, 150, 190 psi. One resolved value gives
    that same value at every quantile. One missing of four means f=1/4=0.25;
    the caller's illustrative limit 0.25 includes equality, 0.2 excludes it.
    Missing policy and zero resolved values cannot establish a usable band.
    EMW uses the existing workflow README conversion: 0.052*1000=52 psi/ppg.
    """
    band = _band(values, 1000, max_unresolved_fraction=limit)
    assert band["numerical_status"] == status
    assert band["validation_status"] == "NOT_VALIDATED"
    assert band["quantile_basis"] == "resolved_draws_only"
    assert band["resolved_draws"] == len(values) - values.count(None)
    assert band["unresolved_draws"] == values.count(None)
    assert band["unresolved_fraction"] == values.count(None) / len(values)
    assert band["max_unresolved_fraction"] == limit
    assert band["unresolved_fraction_check"] == (
        "NOT_EVALUATED" if limit is None else "EVALUATED"
    )
    for name, value in zip(("p10", "p50", "p90"), expected):
        assert band[name + "_psi"] == pytest.approx(value)
        assert band[name + "_emw_ppg"] == pytest.approx(
            None if value is None else value / 52
        )
    json.dumps(band, allow_nan=False)


def test_planted_unresolved_draw_keeps_conditional_collapse_band(tmp_path, monkeypatch):
    """Scripted draws [100, None, 150, 200] give f=1/4, Q=[110,150,190].

    Independent interpolation is written out in the band test above (1996,
    Definition 7). The illustrative caller limit is 1/4. The upper-bound
    fixture has one unresolved value too; conditional collapse quantiles
    must not establish a window. Nominal output is a separate fifth call.
    """
    cfg = yaml.safe_load(INPUT.read_text())
    cfg["profile"] = [cfg["profile"][0]]
    cfg["ensemble"] = {"samples": 4, "sigma": {}, "max_unresolved_fraction": 0.25}
    cfg["polar"] = {"inclinations_deg": []}
    pressures = iter([100, None, 150, 200, 150])
    calls = []

    def scripted_bounds(*args, **kwargs):
        calls.append(args[0])
        assert len(calls) <= 5, "expected four draws followed by one nominal call"
        pressure = next(pressures)
        return {
            "collapse": {"pressure_psi": pressure},
            "fracture_initiation": {"pressure_psi": 300},
            "conservative_ceiling_psi": None if pressure is None else 300,
            "feasible": pressure is not None,
        }

    monkeypatch.setattr(
        "digitalmodel.well.drilling.wellbore_stability.pressure_bounds", scripted_bounds
    )
    result = run_workflow(cfg, tmp_path)
    assert len(calls) == 5, "expected four draws followed by one nominal call"
    row = result["window"][0]
    band = row["curves"]["collapse"]
    assert (
        band["bias_direction"]
        == "unknown (unresolved draws may include numerical misses)"
    )
    policy = result["uncertainty"]["failed_draw_policy"]
    assert "direction is unknown" in policy
    assert "downward bias is possible if" in policy
    assert [band[name + "_psi"] for name in ("p10", "p50", "p90")] == pytest.approx(
        [110, 150, 190]
    )
    assert band["numerical_status"] == "RESOLVED_DRAWS_ONLY"
    assert band["unresolved_draws"] == row["failed_draws"] == 1
    assert band["unresolved_fraction"] == 0.25
    for name in ("pore", "fracture_initiation", "minimum_horizontal_stress"):
        assert row["curves"][name]["unresolved_fraction_check"] == "ALL_DRAWS_REQUIRED"
    assert row["conservative_window"]["low_psi"] is None
    assert row["conservative_window"]["high_psi"] is None
    assert row["conservative_window"]["feasible"] is False
    assert result["screening_only"] is True
    assert result["validation_status"] == "NOT_VALIDATED"
    assert result["uncertainty"]["max_unresolved_fraction"] == 0.25
    assert json.loads((tmp_path / "summary.json").read_text()) == result
    assert json.loads((tmp_path / "window.json").read_text()) == result["window"]


@pytest.mark.parametrize("reverse_depths", [False, True], ids=["forward", "reverse"])
def test_multi_depth_unresolved_draw_accounting(tmp_path, monkeypatch, reverse_depths):
    """Independent synthetic records exercise depth isolation in both orders.

    Four draws per depth, with an illustrative caller limit of 1/4:
    * 1000 ft: [100, None, 150, 200] psi; resolved=3, unresolved=1, f=1/4.
      Linear h=(n-1)*p gives h=[0.2, 1, 1.8], Q=[110, 150, 190] psi.
    * 2000 ft: [None, 400, None, 600] psi; resolved=2, unresolved=2, f=1/2.
      Resolved-only h=[0.1, 0.5, 0.9] gives Q=[420, 500, 580] psi, withheld
      because 1/2 exceeds 1/4; all reported quantiles must be null.
    * 3000 ft: [1000, 1200, 1400, 1600] psi; resolved=4, unresolved=0, f=0.
      h=[0.3, 1.5, 2.7] gives Q=[1060, 1300, 1540] psi.

    These hand calculations use Definition 7 cited in the band test above.
    Synthetic pore pressures 100, 400, 1000 psi identify the depth to the
    scripted bounds; all fracture/ceiling values are 4000 psi. A separate
    nominal call returns 2500 psi and is excluded from the four-draw counts.
    EMW divisors are 52, 104, 156 psi/ppg from the workflow README's 0.052*TVD.
    The policy is supplied for this test, without an engineering acceptance claim.
    """
    records = [
        {
            "tvd_ft": 1000, "pore_pressure_psi": 100,
            "draws": [100, None, 150, 200],
            "resolved": 3, "unresolved": 1, "fraction": 0.25,
            "status": "RESOLVED_DRAWS_ONLY", "reason": None,
            "quantiles": [110, 150, 190], "emw_divisor": 52,
        },
        {
            "tvd_ft": 2000, "pore_pressure_psi": 400,
            "draws": [None, 400, None, 600],
            "resolved": 2, "unresolved": 2, "fraction": 0.5,
            "status": "INDETERMINATE",
            "reason": "UNRESOLVED_FRACTION_EXCEEDS_LIMIT",
            "quantiles": [None, None, None], "emw_divisor": 104,
        },
        {
            "tvd_ft": 3000, "pore_pressure_psi": 1000,
            "draws": [1000, 1200, 1400, 1600],
            "resolved": 4, "unresolved": 0, "fraction": 0,
            "status": "ALL_DRAWS_RESOLVED", "reason": None,
            "quantiles": [1060, 1300, 1540], "emw_divisor": 156,
        },
    ]
    if reverse_depths:
        records.reverse()
    cfg = yaml.safe_load(INPUT.read_text())
    cfg["profile"] = [
        {key: record[key] for key in ("tvd_ft", "pore_pressure_psi")}
        for record in records
    ]
    cfg["ensemble"] = {"samples": 4, "sigma": {}, "max_unresolved_fraction": 0.25}
    cfg["polar"] = {"inclinations_deg": []}
    pressures = {
        record["pore_pressure_psi"]: iter(record["draws"] + [2500])
        for record in records
    }
    calls = []

    def scripted_bounds(case, **kwargs):
        calls.append(case.pore_pressure_psi)
        pressure = next(pressures[case.pore_pressure_psi])
        return {
            "collapse": {"pressure_psi": pressure},
            "fracture_initiation": {"pressure_psi": 4000},
            "conservative_ceiling_psi": None if pressure is None else 4000,
            "feasible": pressure is not None,
        }

    monkeypatch.setattr(
        "digitalmodel.well.drilling.wellbore_stability.pressure_bounds", scripted_bounds
    )
    result = run_workflow(cfg, tmp_path)
    assert calls == [record["pore_pressure_psi"] for record in records for _ in range(5)]
    assert result["screening_only"] is True
    assert result["validation_status"] == "NOT_VALIDATED"
    assert result["model"]["validation_status"] == "NOT_VALIDATED"
    assert result["uncertainty"]["validation_status"] == "NOT_VALIDATED"
    assert result["uncertainty"]["max_unresolved_fraction"] == 0.25
    assert [row["tvd_ft"] for row in result["window"]] == [
        record["tvd_ft"] for record in records
    ]
    for row, expected in zip(result["window"], records):
        band = row["curves"]["collapse"]
        assert row["inputs"]["pore_pressure_psi"] == expected["pore_pressure_psi"]
        assert row["nominal"]["collapse"]["pressure_psi"] == 2500
        assert band["resolved_draws"] == expected["resolved"]
        assert band["unresolved_draws"] == row["failed_draws"] == expected["unresolved"]
        assert row["infeasible_draws"] == expected["unresolved"]
        assert band["unresolved_fraction"] == expected["fraction"]
        assert band["numerical_status"] == expected["status"]
        assert band["indeterminate_reason"] == expected["reason"]
        assert band["quantile_basis"] == "resolved_draws_only"
        assert band["max_unresolved_fraction"] == 0.25
        assert band["unresolved_fraction_check"] == "EVALUATED"
        assert row["validation_status"] == "NOT_VALIDATED"
        for curve in row["curves"].values():
            assert curve["validation_status"] == "NOT_VALIDATED"
        for name, value in zip(("p10", "p50", "p90"), expected["quantiles"]):
            assert band[name + "_psi"] == pytest.approx(value)
            assert band[name + "_emw_ppg"] == pytest.approx(
                None if value is None else value / expected["emw_divisor"]
            )
        window = row["conservative_window"]
        assert window["validation_status"] == "NOT_VALIDATED"
        if expected["unresolved"]:
            assert window["low_psi"] is None
            assert window["high_psi"] is None
            assert window["feasible"] is False
    assert json.loads((tmp_path / "summary.json").read_text()) == result
    assert json.loads((tmp_path / "window.json").read_text()) == result["window"]


@pytest.fixture
def numerical_miss_ensemble(monkeypatch):
    """Prescribe two synthetic realizations while retaining real pressure searches."""
    case = reference(
        sv_psi=2005,
        shmax_psi=2010,
        shmin_psi=2000,
        pore_pressure_psi=1000,
        ucs_psi=12,
        friction_angle_deg=0,
        poisson_ratio=0,
        tensile_strength_psi=0,
    )

    class FixedDraws:
        def standard_normal(self, shape):
            assert shape == (2, 5)
            return np.array([[0.0] * 5, [1.0] * 5])

    monkeypatch.setattr(np.random, "default_rng", lambda seed: FixedDraws())
    return {
        "defaults": asdict(case),
        "profile": [{"tvd_ft": 1000}],
        "ensemble": {
            "samples": 2,
            "sigma": {
                "sv_psi": 2995,
                "shmax_psi": 2990,
                "shmin_psi": 3000,
                "ucs_psi": 988,
                "friction_angle_deg": 30,
            },
        },
        "polar": {"inclinations_deg": []},
    }


@pytest.mark.parametrize("limit", [None, 0.0, 0.5])
def test_numerical_miss_does_not_establish_low_bias(
    tmp_path, numerical_miss_ensemble, limit
):
    """Synthetic missed root 2013 paired with 2750 gives full P50=2381.5 psi.

    At theta=90 deg, axial=1005, hoop=2030-dP and radial=dP. For
    zero friction, max-min=UCS=12 at dP=1013. The isotropic second draw
    gives Pp+(8000-1000)/4=2750. Omitting the lower root raises P50.
    The fraction limit is illustrative, without an engineering acceptance claim.
    """
    cfg = numerical_miss_ensemble
    cfg["ensemble"]["max_unresolved_fraction"] = limit
    case = StabilityInput(**cfg["defaults"])
    coarse = pressure_bounds(case)
    dense = pressure_bounds(case, pressure_samples=2049)
    assert coarse["collapse"]["pressure_psi"] is None
    assert coarse["collapse"]["numerical_status"] == "NO_FEASIBLE_SAMPLED_PRESSURE"
    assert dense["collapse"]["pressure_psi"] == pytest.approx(2013, abs=1e-6)
    assert dense["fracture_initiation"]["pressure_psi"] == pytest.approx(2990)
    result = run_workflow(cfg, tmp_path)
    row = result["window"][0]
    band = row["curves"]["collapse"]
    assert band["resolved_draws"] == band["unresolved_draws"] == 1
    assert band["unresolved_fraction"] == 0.5
    assert (
        band["bias_direction"]
        == "unknown (unresolved draws may include numerical misses)"
    )
    if limit == 0.5:
        assert band["numerical_status"] == "RESOLVED_DRAWS_ONLY"
        assert band["p50_psi"] == pytest.approx(2750, abs=1e-6)
        assert _band([2013, 2750], 1000)["p50_psi"] == 2381.5
        assert band["p50_psi"] > 2381.5
    else:
        assert band["numerical_status"] == "INDETERMINATE"
        assert band["p50_psi"] is None
        assert band["indeterminate_reason"] == (
            "UNRESOLVED_FRACTION_LIMIT_NOT_SUPPLIED"
            if limit is None
            else "UNRESOLVED_FRACTION_EXCEEDS_LIMIT"
        )
    assert row["conservative_window"]["low_psi"] is None
    assert row["conservative_window"]["feasible"] is False
    assert json.loads((tmp_path / "summary.json").read_text()) == result


@pytest.mark.parametrize("limit", [-0.1, 1.1, math.nan, math.inf, "0.25", True])
def test_invalid_unresolved_fraction_limit_rejected_before_output(tmp_path, limit):
    """Fractions lie in [0,1] by definition; nonnumeric policies have no meaning."""
    cfg = yaml.safe_load(INPUT.read_text())
    cfg["ensemble"]["max_unresolved_fraction"] = limit
    with pytest.raises(ValueError, match="max_unresolved_fraction"):
        run_workflow(cfg, tmp_path)
    assert not (tmp_path / "summary.json").exists()


def test_breakout_grid_refinement_and_pressure_scan_agree_with_edge_formula():
    case = reference()
    q = (math.sqrt(1 + 0.6**2) + 0.6) ** 2
    width = 31.3  # Deliberately off every tested grid.
    expected = 3080 + (4440 + 4000 * math.cos(math.radians(width)) - 3500) / (1 + q)
    errors = []
    for nodes in (180, 360, 720):
        out = pressure_bounds(
            case, allowed_breakout_width_deg=width, angular_samples=nodes
        )
        errors.append(abs(out["collapse"]["pressure_psi"] - expected))
    assert errors[2] < errors[1] < errors[0]
    assert errors[2] < 6
    dense = pressure_bounds(
        case,
        allowed_breakout_width_deg=width,
        angular_samples=720,
        pressure_samples=257,
    )
    assert dense["collapse"]["pressure_psi"] == pytest.approx(
        out["collapse"]["pressure_psi"], abs=1e-6
    )


@pytest.mark.parametrize(
    "mutation",
    [
        "negative_sigma",
        "unknown_sigma",
        "zero_depth",
        "invalid_draw",
        "polar_singularity",
    ],
)
def test_workflow_rejects_invalid_uncertainty_and_depth(tmp_path, mutation):
    cfg = yaml.safe_load(INPUT.read_text())
    if mutation == "negative_sigma":
        cfg["ensemble"]["sigma"] = {"ucs_psi": -1}
    elif mutation == "unknown_sigma":
        cfg["ensemble"]["sigma"] = {"typo": 1}
    elif mutation == "invalid_draw":
        cfg["ensemble"]["sigma"] = {"poisson_ratio": 100}
    elif mutation == "polar_singularity":
        cfg["polar"]["inclinations_deg"] = [180]
    else:
        cfg["profile"][0]["tvd_ft"] = 0
    with pytest.raises(ValueError):
        run_workflow(cfg, tmp_path)


def test_cli_runs_without_engine_or_licensed_solver(tmp_path):
    result = subprocess.run(
        [
            sys.executable,
            "-m",
            "digitalmodel.well.drilling.wellbore_stability",
            str(INPUT),
            "--output-dir",
            str(tmp_path),
        ],
        capture_output=True,
        text=True,
        check=False,
    )
    assert result.returncode == 0, result.stderr
    assert (tmp_path / "summary.json").is_file()


@pytest.mark.parametrize("values", [[100, 150], [100, None], [None, None]])
def test_all_draws_required_band_reports_its_policy(values):
    band = _band(values, 1000, require_all_draws=True)
    assert band["unresolved_fraction_check"] == "ALL_DRAWS_REQUIRED"
    assert band["indeterminate_reason"] == (
        "ALL_DRAWS_REQUIRED" if None in values else None
    )
    assert band["p50_psi"] == (None if None in values else 125)


def test_off_grid_shear_ceiling():
    case = StabilityInput(7000, 6300, 4300, .25, 3080, 3670, 30, .25, 0, 0, 800)
    result = pressure_bounds(case, allowed_breakout_width_deg=60)
    assert not result["feasible"]
    assert result["collapse"]["pressure_psi"] == pytest.approx(3772.5, abs=.05)
    assert result["shear_upper"]["pressure_psi"] == pytest.approx(3770, abs=.01)


def test_recurrent_shear_inside_pressure_step():
    case = StabilityInput(7000, 6300, 4300, 0, 3080, 4000, 30, .25, 0, 0, 800)
    result = pressure_bounds(case, allowed_breakout_width_deg=50)
    intervals = result["stable_pressure_intervals_psi"]
    assert len(intervals) == 2
    assert intervals[0][0] == pytest.approx(3080 + (440 + 4000 * math.cos(math.radians(50))) / 4)
    assert intervals[0][1] < 3895 < intervals[1][0]
    assert np.count_nonzero(failure_margin(
        case, kirsch_wall(case, 3895, np.arange(360) / 2)["principal_psi"]
    ) < 0) == 102


def test_boolean_pore_pressure():
    with pytest.raises(ValueError):
        replace(reference(), pore_pressure_psi=False)


def test_masked_principal():
    with pytest.raises(ValueError):
        failure_margin(reference(), np.ma.array([6000, 2000, 1000], mask=[0, 0, 1]))
