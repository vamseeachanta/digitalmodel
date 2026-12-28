"""Matched cases: openpile 1.0.3 against digitalmodel on the same input (#5773).

Each case computes one quantity from one input in both programs. Where they
differ, the case also checks a published value or a hand calculation.

1. API sand p-y springs (O'Neill and Murchison form; C1, C2, C3 from the
   closed-form wedge and flow equations of Reese, Cox and Koop 1974, OTC 2080,
   K0 = 0.4): ``lateral_soil_response`` against openpile ``api_sand``.
2. API soft clay p-y springs (Matlock 1970): ``soft_clay_py`` and the API RP
   2GEO table against openpile ``api_clay``, the curve behind its ``API_clay``
   model.
3. Laterally loaded piles. Clay: FB-MultiPier vs LPILE Example 2-3 (published
   figure readings, see ``test_crosscheck_open_source``). Sand: the D = 3 m
   monopile inputs of Shen et al. (2023), without scour, against the
   Matlock and Reese (1960) long-pile closed form at small load
   (Ay = 2.435, By = 1.623, As = 1.623, Bs = 1.750 for z_max >= 5) and against
   openpile at large load.
4. PISA: openpile ``cowden_clay`` against a
   hand evaluation of the published conic function (Byrne et al. 2020,
   Geotechnique 70(11) 1030-1047, normalisation p/(su D), v G0/(su D)). The
   Cowden parameters also match the Table 4 values pinned in #8603.

The openpile tests run the GPL library in a separate process and are skipped
unless ``DIGITALMODEL_GPL_PYTHON`` names an interpreter that has openpile;
see ``digitalmodel.geotechnical.crosscheck``. The hand calculations run always.
"""

import datetime
import json
import math
import os
import sys
from functools import partial

import numpy as np
import pytest

from digitalmodel.geotechnical import crosscheck
from digitalmodel.geotechnical.crosscheck import (
    GplWorkerUnavailable,
    relative_difference,
)
from digitalmodel.geotechnical.lateral_soil_response import SandPoint, sand_resistance_n_per_m
from digitalmodel.geotechnical.monopile_scour_lateral import (
    SHEN_D3,
    reese_sand_coefficients,
    solve_head_load,
)

FT, INCH, KIP = 0.3048, 0.0254, 4.4482216152605


@pytest.fixture
def gpl():
    """Skip unless the GPL worker interpreter with openpile is available."""
    if not os.environ.get("DIGITALMODEL_GPL_PYTHON"):
        pytest.skip("DIGITALMODEL_GPL_PYTHON not set; openpile runs only in a separate process")
    try:
        found = crosscheck.run_gpl_worker("probe", {"packages": ["openpile"]})
    except GplWorkerUnavailable as exc:
        pytest.skip(f"openpile worker unavailable: {exc}")
    if found.get("openpile") != "1.0.3":
        pytest.skip(f"matched cases are pinned to openpile 1.0.3, found {found.get('openpile')}")


# --- 1. API sand p-y springs --------------------------------------------------


def test_reese_sand_coefficients_hand_calculation_phi_35():
    # alpha = 17.5 deg, beta = 62.5 deg, Ka = tan^2(27.5 deg) = 0.27099, K0 = 0.4.
    # tan(beta) = 1.92098, tan(beta - phi) = tan(27.5 deg) = 0.52057.
    # C2 = 1.92098/0.52057 - 0.27099 = 3.4192
    # C3 = Ka (tan^8 beta - 1) + K0 tan(phi) tan^4 beta (Shen et al. 2023, eq. 2)
    #    = 0.27099 (185.43282 - 1) + 0.4 (0.70021) 13.61737 = 49.97946 + 3.81399 = 53.79345
    tb, tbp, ka = math.tan(math.radians(62.5)), math.tan(math.radians(27.5)), math.tan(math.radians(27.5)) ** 2
    assert ka == pytest.approx(0.27099, abs=1e-5)
    assert (tb**4, tb**8) == pytest.approx((13.61737, 185.43282), abs=1e-5)
    assert ka * (tb**8 - 1) == pytest.approx(49.97946, abs=1e-5)
    assert 0.4 * math.tan(math.radians(35)) * tb**4 == pytest.approx(3.81399, abs=1e-5)
    c1, c2, c3 = reese_sand_coefficients(35.0, 0.4)
    assert c2 == pytest.approx(tb / tbp - ka) == pytest.approx(3.4192, abs=1e-4)
    assert c3 == pytest.approx(49.97946 + 3.81399, abs=1e-5) == pytest.approx(53.793, abs=1e-3)
    assert c1 == pytest.approx(2.9704, abs=1e-4)


def test_api_sand_ultimate_hand_calculation():
    # phi 35 deg, D 3 m, gamma' 10 kN/m3, z 6 m: sigma'v = 60 kPa.
    # shallow (2.970448*6 + 3.419182*3)*60 = 1684.814 kN/m; deep 53.793453*3*60 = 9682.822 kN/m,
    # so the shallow branch governs. Static A = max(3 - 0.8*6/3, 0.9) = 1.4, A pu = 2358.740 kN/m.
    # Cyclic A = 0.9, A pu = 1516.333 kN/m.
    c1, c2, c3 = reese_sand_coefficients(35.0, 0.4)
    assert (c1 * 6 + c2 * 3) * 60 == pytest.approx(1684.814, abs=1e-3)
    assert c3 * 3 * 60 == pytest.approx(9682.822, abs=1e-3)
    point = SandPoint(6.0, 3.0, 10_000.0, c1, c2, c3, 33_930_892.0)
    far = sand_resistance_n_per_m(point, 10.0, cyclic=False) / 1000
    assert far == pytest.approx(2358.740, abs=1e-3)
    far_cyclic = sand_resistance_n_per_m(point, 10.0, cyclic=True) / 1000
    assert far_cyclic == pytest.approx(1516.333, abs=1e-3)


@pytest.mark.parametrize("cyclic", [False, True], ids=["static", "cyclic"])
@pytest.mark.parametrize("friction_angle_deg", [30.0, 35.0, 39.0])
@pytest.mark.parametrize("depth_m", [1.0, 3.0, 6.0, 12.0, 20.0])
def test_api_sand_springs_match_openpile(gpl, friction_angle_deg, depth_m, cyclic):
    # Same grid (3 angles x 5 depths, k = 33,930.892 kN/m3) for static and cyclic curves.
    out = crosscheck.api_sand_curve_difference(
        friction_angle_deg=friction_angle_deg, effective_unit_weight_kn_m3=10.0, depth_m=depth_m,
        diameter_m=3.0, subgrade_modulus_kn_m3=33_930.892, cyclic=cyclic)
    # openpile returns p in float32: about 1e-7 relative.
    assert len(out["y_m"]) == len(out["openpile_kn_m"]) == len(out["ours_kn_m"]) == 20
    assert out["max_relative"] < 1e-6
    assert max(out["openpile_kn_m"]) == pytest.approx(out["a_pu_kn_m"] * math.tanh(4), rel=1e-5)
    if (friction_angle_deg, depth_m) == (35.0, 6.0):
        # Hand values above: static A pu 2358.740 kN/m, cyclic A pu 1516.333 kN/m.
        assert out["a_pu_kn_m"] == pytest.approx(1516.333 if cyclic else 2358.740, abs=1e-3)


def test_api_sand_cyclic_springs_match_openpile(gpl):
    # A second cyclic case at a lower modulus, k = 16,000 kN/m3.
    out = crosscheck.api_sand_curve_difference(
        friction_angle_deg=35.0, effective_unit_weight_kn_m3=10.0, depth_m=6.0, diameter_m=3.0,
        subgrade_modulus_kn_m3=16_000.0, cyclic=True)
    assert len(out["y_m"]) == len(out["openpile_kn_m"]) == 20
    assert out["max_relative"] < 1e-6
    assert out["openpile_kn_m"][-1] == pytest.approx(1516.333 * math.tanh(4), rel=1e-5)


# --- 2. API soft clay p-y springs -----------------------------------------------


@pytest.mark.parametrize("depth_m", [0.5, 2.0, 5.0, 12.0, 30.0])
@pytest.mark.parametrize("case", [
    dict(su_kpa=400 * 0.04788026, effective_unit_weight_kn_m3=110 * 0.157087464, diameter_m=0.5821,
         eps50=0.02),  # Example 2-3 soil
    dict(su_kpa=60.0, effective_unit_weight_kn_m3=8.0, diameter_m=8.0, eps50=0.01),  # monopile
])
def test_api_clay_springs_against_openpile(gpl, case, depth_m):
    out = crosscheck.api_clay_curve_points(depth_m=depth_m, **case)
    # Same pu (3c + gamma' z + J c z/D, capped at 9c) at every depth.
    assert out["pu_openpile_kn_m"] == pytest.approx(out["pu_ours_kn_m"], rel=1e-6)
    assert out["y_over_y50"] == pytest.approx([0, 0.1, 0.3, 1, 3, 8], abs=1e-5)
    op, matlock, table = out["openpile_p_over_pu"], out["matlock_p_over_pu"], out["api_table_p_over_pu"]
    # openpile codes 0.5 (y/y50)**0.33; Matlock (1970) is 0.5 (y/y50)**(1/3).
    # Hand values: 0.5*0.1**0.33 = 0.233868, 0.5*3**0.33 = 0.718489 against
    # 0.232079 and 0.721125. At the sampled points the largest gap is
    # 0.002636 pu (at 3 y50); the analytic gap approaches 0.6908 % of pu just
    # below 8 y50, where float32 rounds 8 y50 up and openpile returns pu.
    assert op[1] == pytest.approx(0.5 * 0.1**0.33, abs=1e-5)
    assert op[4] == pytest.approx(0.5 * 3**0.33, abs=1e-5)
    assert matlock[1] == pytest.approx(0.5 * 0.1 ** (1 / 3), abs=1e-5)
    assert max(abs(a - b) for a, b in zip(op, matlock)) == pytest.approx(0.002636, abs=2e-6)
    # Matlock's 1/3 rounds to every entry of main's API_CLAY_STATIC_TABLE
    # (0.23, 0.33, 0.50, 0.72, 1.00), which is taken as the API RP 2GEO static
    # table ('assumed': the paid standard was not checked; this test pins only
    # the rounding). openpile's 0.33 does not at 0.3 y50: 0.5*0.3**0.33 = 0.336062
    # rounds to 0.34, 0.006062 above the table's 0.33.
    assert all(round(m, 2) == t for m, t in zip(matlock[1:], table[1:]))
    assert round(op[2], 2) == 0.34 and op[2] - table[2] == pytest.approx(0.006062, abs=1e-5)
    assert max(abs(a - b) for a, b in zip(op, table)) == pytest.approx(0.006062, abs=1e-5)


# --- 3. Laterally loaded piles --------------------------------------------------


def matlock_reese_long_pile(ei_kn_m2, nh_kn_m3, shear_kn, moment_kn_m):
    """Ground-line deflection and rotation magnitude, z_max >= 5 (Matlock and Reese 1960)."""
    t = (ei_kn_m2 / nh_kn_m3) ** 0.2
    y0 = 2.435 * shear_kn * t**3 / ei_kn_m2 + 1.623 * moment_kn_m * t**2 / ei_kn_m2
    rotation = 1.623 * shear_kn * t**2 / ei_kn_m2 + 1.750 * moment_kn_m * t / ei_kn_m2
    return t, y0, rotation


def test_sand_pile_small_load_matches_matlock_reese_closed_form():
    # Initial API sand slope k z: Winkler modulus n_h z with n_h = k.
    # 10 kN at the head, 3 m above the mudline: V = 10 kN, M = 30 kN m.
    case, load = SHEN_D3, 10.0
    e = case.head_above_mudline_m
    t, y0, rotation = matlock_reese_long_pile(case.ei_kn_m2, case.subgrade_modulus_kn_m3, load, load * e)
    assert case.embedded_length_m / t >= 5
    assert case.embedded_length_m / t == pytest.approx(5.01, abs=0.01)  # long pile, z_max >= 5
    head = y0 + rotation * e + load * e**3 / (3 * case.ei_kn_m2)
    ours = solve_head_load(case, load)
    # Hand values: T = 4.789 m, y0 = 4.435e-5 m, y_head = 6.729e-5 m.
    assert y0 == pytest.approx(4.435e-5, rel=1e-3)
    assert ours.soil_top_displacement_m == pytest.approx(y0, rel=0.005)
    assert ours.head_displacement_m == pytest.approx(head, rel=0.005)


def test_sand_pile_small_load_openpile_against_closed_form(gpl):
    case, load = SHEN_D3, 10.0
    _, y0, _ = matlock_reese_long_pile(case.ei_kn_m2, case.subgrade_modulus_kn_m3, load,
                                       load * case.head_above_mudline_m)
    eb = crosscheck.openpile_sand_head(case, load, wall_m=0.04)
    timo = crosscheck.openpile_sand_head(case, load, wall_m=0.04, element_type="Timoshenko")
    # openpile's Model builds 15-point springs from 0 to 4 A pu/(k z) (see the
    # spring test below); the first chord is tanh(4/14)/(4/14) = 0.973649 of
    # k z, a 2.635 % stiffness loss. The closed form with n_h scaled by
    # 0.973649 gives 4.500e-5 m, +1.456 % (y0 ~ 0.7055 n_h^-0.6 + 0.2945 n_h^-0.4
    # here). openpile gives 4.494e-5 m: +1.325 % on the closed form and
    # -0.13 % on the softened one, the same mesh offset as digitalmodel's
    # -0.12 %. Timoshenko elements (its default) add about 1.6 %.
    # The softened estimate extrapolates slightly below the long-pile limit of 5.
    chord = math.tanh(4 / 14) / (4 / 14)
    soft_t, y0_soft, _ = matlock_reese_long_pile(
        case.ei_kn_m2, chord * case.subgrade_modulus_kn_m3, load, load * case.head_above_mudline_m)
    assert case.embedded_length_m / soft_t == pytest.approx(4.98462, abs=1e-5)
    assert relative_difference(y0_soft, y0) == pytest.approx(0.01456, abs=5e-5)
    assert relative_difference(eb.mudline_deflection_m, y0) == pytest.approx(0.01325, abs=0.001)
    assert relative_difference(eb.mudline_deflection_m, y0_soft) == pytest.approx(-0.0013, abs=0.001)
    assert relative_difference(timo.mudline_deflection_m, eb.mudline_deflection_m) == pytest.approx(0.016, abs=0.006)


def test_openpile_model_builds_15_point_sand_springs(gpl):
    # openpile 1.0.3 Model requests 15 spring points (construct.py, spring_dim),
    # not api_sand's standalone default of 20: first chord tanh(4/14)/(4/14)
    # = 0.973649 of k z, not tanh(4/19)/(4/19) = 0.985484.
    out = crosscheck.openpile_sand_springs(SHEN_D3, wall_m=0.04)
    assert out["points"] == 15
    # Every 0.5 m element bottom below the mudline, 0.5 to 24 m: 48 nodes, none skipped.
    assert out["depth_m"] == pytest.approx([0.5 * i for i in range(1, 49)], abs=1e-9)
    expected = math.tanh(4 / 14) / (4 / 14)
    assert expected == pytest.approx(0.973649, abs=1e-6)
    assert out["first_chord_over_kz"] == pytest.approx([expected] * len(out["depth_m"]), rel=1e-5)


@pytest.mark.parametrize("load_kn", [1000.0, 5000.0, 10000.0])
def test_sand_pile_matches_openpile(gpl, load_kn):
    ours = solve_head_load(SHEN_D3, load_kn)
    ref = crosscheck.openpile_sand_head(SHEN_D3, load_kn, wall_m=0.04, coarseness=0.25)
    assert relative_difference(ours.head_displacement_m, ref.head_deflection_m) == pytest.approx(0, abs=0.015)
    assert relative_difference(ours.max_moment_kn_m, ref.max_moment_kn_m) == pytest.approx(0, abs=0.005)


def test_example_2_3_openpile_against_published_figure(gpl):
    # Inputs as in test_crosscheck_open_source.example_2_3 (same assumptions on EI).
    psf, pcf, ksi = 0.04788026, 0.157087464, 6894.757
    case = crosscheck.LateralCase(
        diameter_m=2 * (18 + 18) / math.pi * INCH, embedded_length_m=56.7 * FT, load_height_m=10 * FT,
        lateral_load_kn=10 * KIP, ei_kn_m2=4415 * ksi * 8748 * INCH**4, su_kpa=400 * psf,
        effective_unit_weight_kn_m3=110 * pcf, eps50=0.02, j=0.5)
    ref = crosscheck.openpile_lateral_head(case, element_type="EulerBernoulli")
    ours = crosscheck.ours_lateral_head(case)
    results = {name: (r.head_deflection_m / INCH, r.max_moment_kn_m / KIP / FT,
                      r.max_moment_depth_below_head_m / FT) for name, r in (("openpile", ref), ("ours", ours))}
    # Plot readings (Figure 2.3): 2.0 to 2.1 in, about 137 kip-ft, 17 to 18 ft below the head.
    # openpile 2.026 in, 136.4 kip-ft at 16.48 ft: depth 0.52 ft above the reading band.
    # digitalmodel 1.987 in, 138.0 kip-ft at 17.09 ft: deflection 0.013 in below the band.
    assert 2.0 <= results["openpile"][0] <= 2.1 and not 17 <= results["openpile"][2] <= 18
    assert not 2.0 <= results["ours"][0] <= 2.1 and 17 <= results["ours"][2] <= 18
    # Engineering tolerance of this comparison, separate from the readings:
    # deflection and moment within 3 % of the reading band (1.940 to 2.163 in;
    # 132.89 to 141.11 kip-ft), peak depth within 1 ft of it (16 to 19 ft;
    # openpile's 0.5 m nodes resolve the depth only to 0.82 ft).
    for deflection_in, moment_kip_ft, depth_ft in results.values():
        assert 2.0 * 0.97 <= deflection_in <= 2.1 * 1.03
        assert 137 * 0.97 <= moment_kip_ft <= 137 * 1.03
        assert 16.0 <= depth_ft <= 19.0
    assert relative_difference(ours.head_deflection_m, ref.head_deflection_m) == pytest.approx(0, abs=0.03)
    assert relative_difference(ours.max_moment_kn_m, ref.max_moment_kn_m) == pytest.approx(0, abs=0.02)


def test_openpile_report_values_at_printed_precision(gpl):
    """Pin the openpile 1.0.3 outputs printed in rows 3 to 6 of
    docs/oss-landscape/openpile-matched-cases.md at the precision printed there."""
    eb = crosscheck.openpile_sand_head(SHEN_D3, 10.0, wall_m=0.04)
    timo = crosscheck.openpile_sand_head(SHEN_D3, 10.0, wall_m=0.04, element_type="Timoshenko")
    assert eb.mudline_deflection_m == pytest.approx(4.494e-5, abs=5e-9)  # row 3
    assert round(relative_difference(timo.mudline_deflection_m, eb.mudline_deflection_m), 3) == 0.016
    for load_kn, head_m, moment_kn_m in ((1000.0, 6.807e-3, 6054), (5000.0, 3.707e-2, 31933),
                                         (10000.0, 9.131e-2, 70964)):  # row 4
        ref = crosscheck.openpile_sand_head(SHEN_D3, load_kn, wall_m=0.04, coarseness=0.25)
        assert ref.head_deflection_m == pytest.approx(head_m, rel=5e-4)
        assert round(ref.max_moment_kn_m) == moment_kn_m
    psf, pcf, ksi = 0.04788026, 0.157087464, 6894.757  # row 5, Example 2-3 as above
    case = crosscheck.LateralCase(
        diameter_m=2 * (18 + 18) / math.pi * INCH, embedded_length_m=56.7 * FT, load_height_m=10 * FT,
        lateral_load_kn=10 * KIP, ei_kn_m2=4415 * ksi * 8748 * INCH**4, su_kpa=400 * psf,
        effective_unit_weight_kn_m3=110 * pcf, eps50=0.02, j=0.5)
    ref = crosscheck.openpile_lateral_head(case, element_type="EulerBernoulli")
    assert round(ref.head_deflection_m / INCH, 3) == 2.026
    assert round(ref.max_moment_kn_m / KIP / FT, 1) == 136.4
    assert round(ref.max_moment_depth_below_head_m / FT, 1) == 16.5
    ei = 210e6 * math.pi * (8.0**4 - 7.84**4) / 64  # row 6, monopile of test_crosscheck_open_source
    for load_kn, mudline_m, gap in ((1000.0, 9.003e-3, 0.015), (4000.0, 4.336e-2, 0.025)):
        mono = crosscheck.LateralCase(8.0, 40.0, 30.0, load_kn, ei, 60.0, 8.0, 0.01, 0.5)
        ref = crosscheck.openpile_lateral_head(mono, element_type="EulerBernoulli")
        ours = crosscheck.ours_lateral_head(mono, curve="api_table")
        assert ref.mudline_deflection_m == pytest.approx(mudline_m, rel=5e-4)
        assert round(relative_difference(ours.mudline_deflection_m, ref.mudline_deflection_m), 3) == gap
        assert abs(relative_difference(ours.max_moment_kn_m, ref.max_moment_kn_m)) < 0.001

def test_openpile_sand_head_rejects_scour_and_thick_wall():
    from dataclasses import replace

    with pytest.raises(ValueError):
        crosscheck.openpile_sand_head(replace(SHEN_D3, scour_depth_m=4.5), 100.0, wall_m=0.04)
    with pytest.raises(ValueError):
        crosscheck.openpile_sand_head(SHEN_D3, 100.0, wall_m=1.6)
    with pytest.raises(ValueError):
        crosscheck.openpile_sand_head(SHEN_D3, 100.0, wall_m=0.04, element_type="Shear")


def _fake_worker(tmp_path, monkeypatch, reply):
    log = tmp_path / "request.json"
    script = tmp_path / "fake_worker.py"
    script.write_text("import json, sys\n"
                      f"open({str(log)!r}, 'w').write(sys.stdin.read())\n"
                      f"sys.stdout.write({json.dumps(json.dumps(reply))})\n")
    monkeypatch.setenv("DIGITALMODEL_GPL_PYTHON", f'"{sys.executable}"')
    monkeypatch.setenv("DIGITALMODEL_GPL_WORKER", str(script))
    return log


HEAD_REPLY = {"elevation_m": [3.0, 0.0, -24.0], "deflection_m": [0.02, 0.01, 0.0],
              "moment_elevation_m": [3.0, 0.0, -24.0], "moment_kn_m": [0, 300.0, 0]}


@pytest.mark.parametrize("bad", [math.nan, math.inf, 0.0, -0.5, True, None, "0.5"])
def test_openpile_sand_head_refuses_bad_coarseness_before_the_worker(tmp_path, monkeypatch, bad):
    log = _fake_worker(tmp_path, monkeypatch, {"ok": True, "result": HEAD_REPLY})
    with pytest.raises(ValueError, match="coarseness"):
        crosscheck.openpile_sand_head(SHEN_D3, 100.0, wall_m=0.04, coarseness=bad)
    with pytest.raises(ValueError, match="coarseness"):
        crosscheck.openpile_sand_springs(SHEN_D3, wall_m=0.04, coarseness=bad)
    assert not log.exists()


def test_openpile_sand_head_accepts_numpy_scalars(tmp_path, monkeypatch):
    np = pytest.importorskip("numpy")
    log = _fake_worker(tmp_path, monkeypatch, {"ok": True, "result": HEAD_REPLY})
    result = crosscheck.openpile_sand_head(SHEN_D3, np.int32(100), wall_m=np.float32(0.04),
                                           coarseness=np.int64(1))
    args = json.loads(log.read_text())["args"]
    assert (args["lateral_load_kn"], args["coarseness"]) == (100.0, 1.0)
    assert args["wall_m"] == pytest.approx(0.04)
    assert result.head_deflection_m == 0.02
    with pytest.raises(ValueError):
        crosscheck.openpile_sand_head(SHEN_D3, np.float64("nan"), wall_m=0.04)
    with pytest.raises(ValueError):
        crosscheck.openpile_sand_head(SHEN_D3, 100.0, wall_m=np.bool_(True))


def test_positive_refuses_numpy_time_spans(monkeypatch):
    np = pytest.importorskip("numpy")
    from dataclasses import replace

    monkeypatch.setattr(crosscheck, "run_gpl_worker", lambda *_: pytest.fail("invalid scour sent"))
    with pytest.raises(ValueError, match="scour_depth_m"):
        crosscheck.openpile_sand_springs(replace(SHEN_D3, scour_depth_m=np.timedelta64(0, "ns")), wall_m=0.04)
    for value in (np.timedelta64(100, "ns"), np.timedelta64(100), np.timedelta64(100, "s"),
                  np.timedelta64("NaT")):
        with pytest.raises(ValueError):
            crosscheck._positive("x", value)
    assert crosscheck._positive("x", np.int32(3)) == 3.0
    assert crosscheck._positive("x", np.uint8(3)) == 3.0
    assert crosscheck._positive("x", np.float32(0.5)) == 0.5


def test_openpile_sand_head_refuses_time_span_load_before_the_worker(tmp_path, monkeypatch):
    np = pytest.importorskip("numpy")
    log = _fake_worker(tmp_path, monkeypatch, {"ok": True, "result": HEAD_REPLY})
    with pytest.raises(ValueError, match="lateral_load_kn"):
        crosscheck.openpile_sand_head(SHEN_D3, np.timedelta64(100, "ns"), wall_m=0.04)
    with pytest.raises(ValueError, match="depth_m"):
        crosscheck.api_sand_curve_difference(
            friction_angle_deg=35.0, effective_unit_weight_kn_m3=10.0, depth_m=np.timedelta64(6, "ns"),
            diameter_m=1.0, subgrade_modulus_kn_m3=16300.0)
    with pytest.raises(ValueError, match="diameter_m"):
        crosscheck.LateralCase(np.timedelta64(2, "ns"), 10.0, 1.0, 10.0, 1e5, 20.0, 17.0, 0.02)
    assert not log.exists()


@pytest.mark.parametrize("field, bad", [
    ("subgrade_modulus_kn_m3", None), ("subgrade_modulus_kn_m3", math.nan), ("subgrade_modulus_kn_m3", 0.0),
    ("ei_kn_m2", math.nan), ("ei_kn_m2", None), ("effective_unit_weight_kn_m3", math.nan),
    ("embedded_length_m", math.nan), ("embedded_length_m", 0.0), ("head_above_mudline_m", math.nan),
    ("head_above_mudline_m", None), ("head_above_mudline_m", -1.0), ("diameter_m", math.nan),
    ("friction_angle_deg", math.nan), ("friction_angle_deg", 90.0), ("friction_angle_deg", None),
    ("scour_depth_m", False), ("embedded_length_m", 0.0001),
    ("k0", 0.5), ("k0", 1.0), ("k0", 0.0), ("k0", math.nan), ("k0", None), ("k0", "x"),
])
def test_openpile_sand_case_values_checked_before_the_worker(tmp_path, monkeypatch, field, bad):
    from dataclasses import replace

    log = _fake_worker(tmp_path, monkeypatch, {"ok": True, "result": HEAD_REPLY})
    case = replace(SHEN_D3, **{field: bad})
    with pytest.raises(ValueError, match=field):
        crosscheck.openpile_sand_head(case, 100.0, wall_m=0.04)
    with pytest.raises(ValueError, match=field):
        crosscheck.openpile_sand_springs(case, wall_m=0.04)
    assert not log.exists()


def test_api_sand_curve_difference_checks_phi_before_the_worker(tmp_path, monkeypatch):
    np = pytest.importorskip("numpy")
    log = _fake_worker(tmp_path, monkeypatch, {"ok": True, "result": HEAD_REPLY})
    args = dict(effective_unit_weight_kn_m3=10.0, depth_m=6.0, diameter_m=1.0, subgrade_modulus_kn_m3=16300.0)
    for bad in (np.timedelta64(35, "ns"), math.nan, None, 90.0, 0.0, "35"):
        with pytest.raises(ValueError, match="friction_angle_deg"):
            crosscheck.api_sand_curve_difference(friction_angle_deg=bad, **args)
    assert not log.exists()
    with pytest.raises(RuntimeError):  # the fake reply is not a curve; phi reached the worker as a float
        crosscheck.api_sand_curve_difference(friction_angle_deg=np.float32(35.0), **args)
    sent = json.loads(log.read_text())["args"]["phi"]
    assert type(sent) is float and sent == 35.0


def test_openpile_sand_head_sends_no_k0_and_accepts_numpy_k0(tmp_path, monkeypatch):
    from dataclasses import replace

    np = pytest.importorskip("numpy")
    log = _fake_worker(tmp_path, monkeypatch, {"ok": True, "result": HEAD_REPLY})
    crosscheck.openpile_sand_head(replace(SHEN_D3, k0=np.float64(0.4)), 100.0, wall_m=0.04)
    assert "k0" not in json.loads(log.read_text())["args"]
    log.unlink()
    with pytest.raises(ValueError, match="k0"):  # float32(0.4) is 0.40000000596..., not 0.4
        crosscheck.openpile_sand_head(replace(SHEN_D3, k0=np.float32(0.4)), 100.0, wall_m=0.04)
    assert not log.exists()


def test_openpile_sand_head_accepts_zero_head_and_numpy_case_values(tmp_path, monkeypatch):
    from dataclasses import replace

    np = pytest.importorskip("numpy")
    log = _fake_worker(tmp_path, monkeypatch, {"ok": True, "result": HEAD_REPLY})
    case = replace(SHEN_D3, head_above_mudline_m=0.0, embedded_length_m=np.int32(24),
                   subgrade_modulus_kn_m3=np.float32(33930.9))
    crosscheck.openpile_sand_head(case, 100.0, wall_m=0.04)
    args = json.loads(log.read_text())["args"]
    assert (args["top_m"], args["bottom_m"]) == (0.0, -24.0)
    assert args["k_kn_m3"] == pytest.approx(33930.9, rel=1e-7)


@pytest.mark.parametrize("column", ["elevation_m", "deflection_m", "moment_elevation_m", "moment_kn_m"])
def test_openpile_sand_head_refuses_missing_column(tmp_path, monkeypatch, column):
    _fake_worker(tmp_path, monkeypatch, {"ok": True, "result": {**HEAD_REPLY, column: []}})
    with pytest.raises(RuntimeError, match=column):
        crosscheck.openpile_sand_head(SHEN_D3, 100.0, wall_m=0.04)
    reply = {k: v for k, v in HEAD_REPLY.items() if k != column}
    _fake_worker(tmp_path, monkeypatch, {"ok": True, "result": reply})
    with pytest.raises(RuntimeError, match=column):
        crosscheck.openpile_sand_head(SHEN_D3, 100.0, wall_m=0.04)


@pytest.mark.parametrize("column", ["elevation_m", "deflection_m", "moment_elevation_m", "moment_kn_m"])
def test_openpile_sand_head_refuses_nan_in_result(tmp_path, monkeypatch, column):
    values = list(HEAD_REPLY[column])
    values[1] = math.nan
    _fake_worker(tmp_path, monkeypatch, {"ok": True, "result": {**HEAD_REPLY, column: values}})
    with pytest.raises(RuntimeError):
        crosscheck.openpile_sand_head(SHEN_D3, 100.0, wall_m=0.04)


def test_openpile_sand_springs_request(tmp_path, monkeypatch):
    reply = {"points": 15, "depth_m": [0.5], "first_chord_over_kz": [0.973649]}
    log = _fake_worker(tmp_path, monkeypatch, {"ok": True, "result": reply})
    assert crosscheck.openpile_sand_springs(SHEN_D3, wall_m=0.04) == reply
    request = json.loads(log.read_text())
    assert request["op"] == "openpile_sand_springs"
    assert (request["args"]["element_type"], request["args"]["k_kn_m3"]) == (
        "EulerBernoulli", pytest.approx(SHEN_D3.subgrade_modulus_kn_m3))


def test_openpile_sand_head_request(tmp_path, monkeypatch):
    log = tmp_path / "request.json"
    script = tmp_path / "fake_worker.py"
    reply = {"ok": True, "result": {"elevation_m": [3.0, 0.0, -24.0], "deflection_m": [0.02, 0.01, 0.0],
                                    "moment_elevation_m": [3.0, 0.0, -24.0], "moment_kn_m": [0, 300.0, 0]}}
    script.write_text("import json, sys\n"
                      f"open({str(log)!r}, 'w').write(sys.stdin.read())\n"
                      f"sys.stdout.write({json.dumps(json.dumps(reply))})\n")
    monkeypatch.setenv("DIGITALMODEL_GPL_PYTHON", f'"{sys.executable}"')
    monkeypatch.setenv("DIGITALMODEL_GPL_WORKER", str(script))
    result = crosscheck.openpile_sand_head(SHEN_D3, 100.0, wall_m=0.04)
    args = json.loads(log.read_text())["args"]
    assert args["total_unit_weight_kn_m3"] == pytest.approx(20.4)
    assert (args["phi_deg"], args["element_type"], args["top_m"], args["bottom_m"]) == (
        39.0, "EulerBernoulli", 3.0, -24.0)
    assert (result.head_deflection_m, result.max_moment_kn_m, result.max_moment_depth_below_head_m) == (
        0.02, 300.0, 3.0)


# --- 4. PISA (Cowden clay) -------------------------------------------------------


def conic(x, x_u, n, k, y_u):
    """Published PISA conic, solved for y/y_u (Byrne et al. 2020):
    -n (y/y_u - x/x_u)^2 + (1 - n)(y/y_u - x k/y_u)(y/y_u - 1) = 0, y = y_u beyond x_u.
    """
    if x >= x_u:
        return y_u
    a = 1 - 2 * n
    b = 2 * n * x / x_u - (1 - n) * (1 + x * k / y_u)
    c = (1 - n) * x * k / y_u - n * (x / x_u) ** 2
    return y_u * 2 * c / (-b + math.sqrt(b * b - 4 * a * c))


def cowden_py_parameters(depth_m, diameter_m):
    """Byrne et al. (2020), Table 4, second stage, as recorded in #8603."""
    r = depth_m / diameter_m
    return 241.4, 0.9390 - 0.03345 * r, 10.6 - 1.650 * r, 10.7 - 7.101 * math.exp(-0.3085 * r)


def test_conic_limits_by_hand():
    # n = 0 is the bilinear form min(k x, y_u); x = x_u gives y_u for any n.
    assert conic(0.5, 10.0, 0.0, 2.0, 4.0) == pytest.approx(1.0)
    assert conic(5.0, 10.0, 0.0, 2.0, 4.0) == pytest.approx(4.0)
    assert conic(10.0 - 1e-9, 10.0, 0.7, 2.0, 4.0) == pytest.approx(4.0, rel=1e-6)
    # Hand value, Cowden X/D = 0.5, x = 0.1 x_u = 24.14: k 9.775, n 0.92228,
    # y_u 4.6140; a -0.84455, b -3.8682, c 3.9657, y/y_u 0.86271, p/(su D) 3.9806.
    x_u, n, k, y_u = cowden_py_parameters(4.0, 8.0)
    assert (k, n, y_u) == pytest.approx((9.775, 0.922275, 4.6140), rel=1e-4)
    assert conic(24.14, x_u, n, k, y_u) == pytest.approx(3.9806, rel=2e-4)
    from digitalmodel.geotechnical.pisa_py import pisa_cowden_clay_py

    curve = pisa_cowden_clay_py(depth_m=4, su_kpa=100, diameter_m=8, g0_kpa=50_000,
                               normalized_displacements=(0.1, 1.0))
    assert curve.resistances[1] / 800 == pytest.approx(3.9806, rel=2e-4)


@pytest.mark.parametrize("depth_m", [1.0, 4.0, 8.0, 16.0, 30.0])
def test_openpile_cowden_clay_matches_published_conic(gpl, depth_m):
    su, g0, d = 100.0, 50_000.0, 8.0
    y, p = crosscheck.openpile_pisa_curve("cowden_clay", X=depth_m, Su=su, G0=g0, D=d)
    x_u, n, k, y_u = cowden_py_parameters(depth_m, d)
    assert len(y) == len(p) == 20
    for yi, pi in zip(y, p):
        x_bar = yi * g0 / (su * d)
        assert pi / (su * d) == pytest.approx(conic(x_bar, x_u, n, k, y_u), rel=1e-4, abs=1e-6)
    assert p[-1] / (su * d) == pytest.approx(y_u, rel=1e-6)


def test_pisa_curve_rejects_unknown_model():
    with pytest.raises(ValueError):
        crosscheck.openpile_pisa_curve("api_clay", X=1.0)


# --- Malformed worker replies (#5773 review round 2) ----------------------------

SAND_ARGS = dict(friction_angle_deg=35.0, effective_unit_weight_kn_m3=10.0, depth_m=6.0, diameter_m=3.0)


def _curve(n, y_scale=0.01, p_scale=100.0):
    return {"y_m": [y_scale * i for i in range(n)], "p_kn_m": [p_scale * i for i in range(n)]}


MALFORMED_CURVES = {
    # The second reader's three replies: an origin pair plus an unpaired peak,
    # an origin only, and a force with no displacement.
    "unpaired_peak": {"y_m": [0.0], "p_kn_m": [0.0, 2357.1574758916204]},
    "origin_only": {"y_m": [0.0], "p_kn_m": [0.0]},
    "no_displacement": {"y_m": [], "p_kn_m": [3691.226448587819]},
    "missing_p": {"y_m": [0.01 * i for i in range(20)]},
    "missing_y": {"p_kn_m": [100.0 * i for i in range(20)]},
    "p_not_list": {"y_m": [0.01 * i for i in range(20)], "p_kn_m": 5.0},
    "collapsed": _curve(20, y_scale=0, p_scale=0),
    "short_both": _curve(19),
    "long_both": _curve(21),
    "nan_p": {**_curve(20), "p_kn_m": [math.nan] + _curve(20)["p_kn_m"][1:]},
    "inf_y": {**_curve(20), "y_m": _curve(20)["y_m"][:-1] + [math.inf]},
    "null_y": {**_curve(20), "y_m": [None] + _curve(20)["y_m"][1:]},
    "bool_p": {**_curve(20), "p_kn_m": [True] + _curve(20)["p_kn_m"][1:]},
}


@pytest.mark.parametrize("reply", MALFORMED_CURVES.values(), ids=MALFORMED_CURVES.keys())
def test_api_sand_curve_refuses_malformed_reply(tmp_path, monkeypatch, reply):
    _fake_worker(tmp_path, monkeypatch, {"ok": True, "result": reply})
    for k, cyclic in ((33_930.892, False), (16_000.0, True)):
        with pytest.raises(RuntimeError, match="openpile curve"):
            crosscheck.api_sand_curve_difference(**SAND_ARGS, subgrade_modulus_kn_m3=k, cyclic=cyclic)


@pytest.mark.parametrize("reply", MALFORMED_CURVES.values(), ids=MALFORMED_CURVES.keys())
def test_pisa_curve_refuses_malformed_reply(tmp_path, monkeypatch, reply):
    _fake_worker(tmp_path, monkeypatch, {"ok": True, "result": reply})
    with pytest.raises(RuntimeError, match="openpile curve"):
        crosscheck.openpile_pisa_curve("cowden_clay", X=4.0, Su=100.0, G0=50_000.0, D=8.0)


CLAY_ARGS = dict(su_kpa=60.0, effective_unit_weight_kn_m3=8.0, depth_m=5.0, diameter_m=8.0, eps50=0.01)


@pytest.mark.parametrize("reply", [
    {"y_m": [0.0], "p_kn_m": [0.0, 1000.0]}, {"y_m": [], "p_kn_m": []}, _curve(7), _curve(9),
    {**_curve(8), "p_kn_m": [0.0, math.nan] + [1.0] * 6}, {"y_m": [0.0] * 8},
    _curve(8, y_scale=0.001),
], ids=["unpaired", "empty", "short", "long", "nan", "missing_p", "wrong_grid"])
def test_api_clay_curve_refuses_malformed_reply(tmp_path, monkeypatch, reply):
    _fake_worker(tmp_path, monkeypatch, {"ok": True, "result": reply})
    with pytest.raises(RuntimeError, match="openpile curve"):
        crosscheck.api_clay_curve_points(**CLAY_ARGS)


def test_curve_requests_name_the_point_count(tmp_path, monkeypatch):
    log = _fake_worker(tmp_path, monkeypatch, {"ok": True, "result": _curve(20)})
    out = crosscheck.api_sand_curve_difference(**SAND_ARGS, subgrade_modulus_kn_m3=16_000.0)
    assert json.loads(log.read_text())["args"]["output_length"] == 20 and len(out["ours_kn_m"]) == 20
    y, p = crosscheck.openpile_pisa_curve("cowden_clay", X=4.0, Su=100.0, G0=50_000.0, D=8.0)
    assert json.loads(log.read_text())["args"]["output_length"] == 20 and len(y) == len(p) == 20
    y50 = 2.5 * 0.01 * 8.0
    reply = {"y_m": [r * y50 for r in (0, 0.1, 0.3, 1, 3, 8, 9, 10)], "p_kn_m": [float(i) for i in range(8)]}
    _fake_worker(tmp_path, monkeypatch, {"ok": True, "result": reply})
    out = crosscheck.api_clay_curve_points(**CLAY_ARGS)
    assert json.loads(log.read_text())["args"]["output_length"] == 8
    assert out["y_over_y50"] == pytest.approx([0, 0.1, 0.3, 1, 3, 8])


@pytest.mark.parametrize("reply", [
    {"points": 15, "depth_m": [], "first_chord_over_kz": []},
    {"points": 15, "depth_m": [0.5, 1.0], "first_chord_over_kz": [0.97]},
    {"points": 15, "depth_m": [0.5], "first_chord_over_kz": [math.nan]},
    {"points": 15, "first_chord_over_kz": [0.97]},
    {"points": True, "depth_m": [0.5], "first_chord_over_kz": [0.97]},
    {"points": 15, "depth_m": [0.5], "first_chord_over_kz": [0.0]},
    {"points": 15, "depth_m": [-0.5], "first_chord_over_kz": [0.97]},
], ids=["empty", "uneven", "nan", "missing_depth", "bad_count", "no_stiffness", "negative_depth"])
def test_openpile_sand_springs_refuses_malformed_reply(tmp_path, monkeypatch, reply):
    _fake_worker(tmp_path, monkeypatch, {"ok": True, "result": reply})
    with pytest.raises(RuntimeError, match="springs"):
        crosscheck.openpile_sand_springs(SHEN_D3, wall_m=0.04)


def _worker_module():
    import importlib.util
    from pathlib import Path

    spec = importlib.util.spec_from_file_location("geotech_gpl_worker", Path(crosscheck.GPL_WORKER))
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)  # the worker imports openpile only inside its operations
    return module


def _synthetic_springs(np):
    """openpile's layout for SHEN_D3 at 0.5 m: 6 element bottoms at or above the
    mudline (zg 2.5 .. 0, no spring), 48 below (zg -0.5 .. -24), 15 points,
    y1 = 0.001 m and p1 = y1 k z tanh(4/14)/(4/14)."""
    k, ratio = 33_930.892, math.tanh(4 / 14) / (4 / 14)
    zg = np.array([2.5 - 0.5 * i for i in range(54)])
    springs = np.zeros((54, 2, 2, 15), dtype=np.float32)
    for i, z in enumerate(zg):
        if z < 0:
            springs[i, 1, 1, 1] = 0.001
            springs[i, 1, 0, 1] = 0.001 * k * -z * ratio
    return springs, zg, k, ratio


def test_worker_first_chord_ratios_cover_every_node():
    np = pytest.importorskip("numpy")
    springs, zg, k, ratio = _synthetic_springs(np)
    depth, chord = _worker_module().first_chord_ratios(springs, zg, np.float32(k))
    assert depth == pytest.approx([0.5 * i for i in range(1, 49)], abs=1e-9)
    assert chord == pytest.approx([ratio] * 48, rel=1e-6)


@pytest.mark.parametrize("bad_y1", [0.0, -0.001, math.nan, math.inf])
def test_worker_first_chord_ratios_refuse_failed_spring(bad_y1):
    # The second reader's repro: the spring at 3 m below the mudline set to 0 or NaN.
    np = pytest.importorskip("numpy")
    springs, zg, k, _ = _synthetic_springs(np)
    at_3m = int(np.where(zg == -3.0)[0][0])
    springs[at_3m, 1, 1, 1] = bad_y1
    with pytest.raises(ValueError, match="3.0 m"):
        _worker_module().first_chord_ratios(springs, zg, k)
    springs, zg, k, _ = _synthetic_springs(np)
    springs[at_3m, 1, 0, 1] = bad_y1
    with pytest.raises(ValueError, match="3.0 m"):
        _worker_module().first_chord_ratios(springs, zg, k)


def test_worker_first_chord_ratios_refuse_uneven_or_nan_depths():
    np = pytest.importorskip("numpy")
    springs, zg, k, _ = _synthetic_springs(np)
    with pytest.raises(ValueError, match="element depths"):
        _worker_module().first_chord_ratios(springs, zg[:-1], k)
    zg = zg.copy()
    zg[10] = np.nan
    with pytest.raises(ValueError, match="not finite"):
        _worker_module().first_chord_ratios(springs, zg, k)


COWDEN_ARGS = dict(X=4.0, Su=100.0, G0=50_000.0, D=8.0)
DUNKIRK_ARGS = dict(X=4.0, sig=40.0, Dr=75.0, G0=60_000.0, D=8.0, L=32.0)


@pytest.mark.parametrize("change", [
    {"Su": True}, {"Su": 0}, {"Su": -1}, {"D": None}, {"G0": math.nan}, {"G0": "50000"},
    {"X": -1}, {"X": 56},  # z/D = 7 gives k = -0.95, which openpile replaces by the secant
    {"output_length": 20}, {"unused": 1},
])
def test_cowden_refuses_invalid_case_before_worker(monkeypatch, change):
    monkeypatch.setattr(crosscheck, "run_gpl_worker", lambda *_: pytest.fail("invalid Cowden case sent"))
    with pytest.raises(ValueError):
        crosscheck.openpile_pisa_curve("cowden_clay", **(COWDEN_ARGS | change))


@pytest.mark.parametrize("change", [
    {"Dr": -1}, {"Dr": 0}, {"Dr": 100}, {"Dr": 101}, {"X": 33}, {"sig": 0}, {"L": 0},
])
def test_dunkirk_refuses_invalid_case_before_worker(monkeypatch, change):
    monkeypatch.setattr(crosscheck, "run_gpl_worker", lambda *_: pytest.fail("invalid Dunkirk case sent"))
    with pytest.raises(ValueError):
        crosscheck.openpile_pisa_curve("dunkirk_sand", **(DUNKIRK_ARGS | change))


def test_pisa_boundary_inputs(monkeypatch):
    monkeypatch.setattr(crosscheck, "run_gpl_worker", lambda *_: _curve(20))
    crosscheck.openpile_pisa_curve("cowden_clay", **(COWDEN_ARGS | {"X": 0}))
    for density in (45, 90):
        crosscheck.openpile_pisa_curve("dunkirk_sand", **(DUNKIRK_ARGS | {"Dr": density, "X": 32}))


@pytest.mark.parametrize("change", [{"su_kpa": True}, {"eps50": None}, {"j": "0.5"}])
def test_clay_refuses_invalid_case_before_worker(monkeypatch, change):
    monkeypatch.setattr(crosscheck, "run_gpl_worker", lambda *_: pytest.fail("invalid clay case sent"))
    with pytest.raises(ValueError, match=next(iter(change))):
        crosscheck.api_clay_curve_points(**(CLAY_ARGS | change))


@pytest.mark.parametrize("change", [{"cyclic": "False"}, {"depth_m": 1e308}, {"diameter_m": 10**400}])
def test_sand_refuses_invalid_case_before_worker(monkeypatch, change):
    monkeypatch.setattr(crosscheck, "run_gpl_worker", lambda *_: pytest.fail("invalid sand case sent"))
    with pytest.raises(ValueError):
        crosscheck.api_sand_curve_difference(**(SAND_ARGS | change), subgrade_modulus_kn_m3=16000)


def test_clay_head_numeric_inputs(monkeypatch):
    from dataclasses import replace

    np = pytest.importorskip("numpy")
    case = crosscheck.LateralCase(1, 10, 3, np.int32(10), 1e6, 20, 7, 0.02)

    def worker(op, args):
        json.dumps(args)  # NumPy scalars must already have been converted.
        return HEAD_REPLY

    monkeypatch.setattr(crosscheck, "run_gpl_worker", worker)
    with pytest.raises(ValueError, match="load_height_m"):
        replace(case, load_height_m=True)
    with pytest.raises(ValueError, match="coarseness"):
        crosscheck.openpile_lateral_head(case, coarseness=True)
    with pytest.raises(ValueError, match="embedded_length_m"):
        crosscheck.openpile_lateral_head(replace(case, embedded_length_m=0.0001))
    assert crosscheck.openpile_lateral_head(case, coarseness=np.float32(0.5)).head_deflection_m == 0.02


@pytest.mark.parametrize("bad", [None, True, "1", 10**400])
def test_head_rejects_non_numeric_or_unrepresentable_results(bad):
    with pytest.raises(RuntimeError):
        crosscheck._head_result(HEAD_REPLY | {"moment_kn_m": [0, bad, 0]}, 3)


@pytest.mark.parametrize("bad", [False, 0, -1, math.inf, math.nan, 1e308])
def test_worker_rejects_invalid_chord_modulus(bad):
    np = pytest.importorskip("numpy")
    springs, zg, _, _ = _synthetic_springs(np)
    with pytest.raises(ValueError):
        _worker_module().first_chord_ratios(springs, zg, bad)


def test_worker_chord_refuses_nonphysical_values():
    np = pytest.importorskip("numpy")
    springs, zg, k, _ = _synthetic_springs(np)
    chord = _worker_module().first_chord_ratios
    for invalid in (np.timedelta64(100, "ns"), 10**400):
        with pytest.raises(ValueError, match="k"):
            chord(springs, zg, invalid)
    with pytest.raises(ValueError, match="depth"):
        chord(springs, [*zg[:-1], "-24"], k)
    with pytest.raises(ValueError, match="mudline"):
        chord([], [], k)


# --- 5. PISA moment and base springs (m-theta, H_B, M_B) ---------------------

PISA_SPRING_CASES = [
    ("distributed_moment", "cowden_clay", dict(X=4.0, Su=100.0, G0=50_000.0, D=8.0)),
    ("base_shear", "cowden_clay", dict(Su=100.0, G0=50_000.0, D=8.0, L=32.0)),
    ("base_moment", "cowden_clay", dict(Su=100.0, G0=50_000.0, D=8.0, L=32.0)),
    ("distributed_moment", "dunkirk_sand", dict(sig=40.0, X=4.0, Dr=75.0, G0=60_000.0, p=500.0, D=8.0, L=32.0)),
    ("base_shear", "dunkirk_sand", dict(sig=320.0, Dr=75.0, G0=150_000.0, D=8.0, L=32.0)),
    ("base_moment", "dunkirk_sand", dict(sig=320.0, Dr=75.0, G0=150_000.0, D=8.0, L=32.0)),
]


def test_pisa_spring_ultimate_points_by_hand():
    # Cowden m-theta, z/D = 0.5 (Byrne et al. 2020, Table 4): k = 1.420 - 0.09643 (0.5) = 1.371785,
    # m_u = 0.2899 - 0.04775 (0.5) = 0.266025; m = m_u su D^2 = 0.266025 (100)(64) = 1702.56 kN m/m
    # at theta = (m_u / k) su / G0 = 0.193926 (0.002) = 3.87852e-4 rad.
    ours = crosscheck.pisa_spring_ultimate("distributed_moment", "cowden_clay", **PISA_SPRING_CASES[0][2])
    assert ours == pytest.approx((3.87852e-4, 1702.56), rel=1e-5)
    # GDSM M_B, Dr 0.75, L/D 4 (Burd et al. 2020, Table 6): m_u = 0.09981 + 0.3710 (0.75)
    # + (0.01998 - 0.09041 (0.75)) 4 = 0.37806 - 0.19131 = 0.18675; M = 0.18675 (320)(512) = 30597 kN m
    # at theta = psi_u sig / G0 = 44.89 (320 / 150000) = 0.095765 rad.
    ours = crosscheck.pisa_spring_ultimate("base_moment", "dunkirk_sand", **PISA_SPRING_CASES[5][2])
    assert ours == pytest.approx((0.095765, 30597.0), rel=1e-4)


@pytest.mark.parametrize("component,model,args", PISA_SPRING_CASES)
def test_openpile_pisa_springs_match_digitalmodel(gpl, component, model, args):
    diff = crosscheck.pisa_spring_difference(component, model, **args)
    assert diff["points"] == 20
    assert diff["max_abs_difference_over_ultimate"] < 1e-5  # openpile float32
    assert diff["ultimate_openpile"] == pytest.approx(diff["ultimate_ours"], rel=1e-6)


def _spring_reply(n=20, last=1.0):
    x = [0.0] + [i / (n - 2) for i in range(1, n - 1)] + [1.1]
    return {"deformation": x, "resistance": [min(v, 1.0) * last for v in x]}


@pytest.mark.parametrize("component", ["py", "distributed_moment", "base_shear", "base_moment"])
@pytest.mark.parametrize("density", [45, 90])
@pytest.mark.parametrize("length", [16, 48])
def test_dunkirk_worker_boundary(tmp_path, monkeypatch, component, density, length):
    # Record the adapter's JSON at the subprocess boundary without requiring OpenPile.
    model = "dunkirk_sand"
    if component == "py":
        adapter = partial(crosscheck.openpile_pisa_curve, model)
        args = DUNKIRK_ARGS
        reply = _curve(20)
        op = "pisa_py"
    else:
        adapter = partial(crosscheck.openpile_pisa_spring, component, model)
        args = next(a for c, m, a in PISA_SPRING_CASES if (c, m) == (component, model))
        reply = _spring_reply()
        op = "pisa_spring"
    log = _fake_worker(tmp_path, monkeypatch, {"ok": True, "result": reply})
    case = args | {"Dr": density, "L": length}
    for change in ({"Dr": 44}, {"Dr": 95}, {"L": 15}, {"L": 56}):
        with pytest.raises(ValueError, match="not established"):
            adapter(**(case | change))
        assert not log.exists()

    expected = {"model": model, "output_length": 20, **case}
    result = adapter(**case)
    if component != "py":
        expected["component"] = component
        if component in ("base_shear", "base_moment"):
            expected["X"] = length
    assert json.loads(log.read_text()) == {"op": op, "args": expected}
    assert result == tuple(reply.values())


def test_dunkirk_rejects_nonfinite_worker_knee(tmp_path, monkeypatch):
    # OpenPile 1.0.3 returned NaN at the penultimate point but a finite tail.
    component, model, args = PISA_SPRING_CASES[3]
    case = args | {"Dr": 45, "L": 48}
    # p D [0.2605 + (-0.1989 + 0.2019 Dr) X/L] with Dr as a fraction.
    _, ultimate = crosscheck.pisa_spring_ultimate(component, model, **case)
    assert ultimate == pytest.approx(1005.985)
    reply = _spring_reply(last=ultimate)
    reply["resistance"][-2] = math.nan
    _fake_worker(tmp_path, monkeypatch, {"ok": True, "result": reply})
    with pytest.raises(RuntimeError, match="invalid resistance"):
        crosscheck.openpile_pisa_spring(component, model, **case)


def test_pisa_spring_request_and_point_count(monkeypatch):
    sent = []
    monkeypatch.setattr(crosscheck, "run_gpl_worker", lambda op, a: sent.append((op, a)) or _spring_reply())
    crosscheck.openpile_pisa_spring("base_shear", "cowden_clay", Su=np.int32(100), G0=50_000, D=8.0, L=32.0)
    op, a = sent[0]
    # openpile's base functions take the base depth X; it is the embedded length.
    assert op == "pisa_spring" and a == {"component": "base_shear", "model": "cowden_clay", "output_length": 20,
                                         "Su": 100.0, "G0": 50_000.0, "D": 8.0, "L": 32.0, "X": 32.0}
    assert all(type(v) is float for k, v in a.items() if k not in ("component", "model", "output_length"))


@pytest.mark.parametrize("change", [
    {"Su": True}, {"Su": np.bool_(True)}, {"Su": 0}, {"G0": math.nan}, {"G0": math.inf}, {"D": None},
    {"D": "8"}, {"L": complex(32, 0)}, {"L": np.timedelta64(32, "s")}, {"L": datetime.timedelta(1)},
    {"X": 1.0}, {"output_length": 20},
])
def test_pisa_spring_refuses_invalid_case_before_worker(monkeypatch, change):
    monkeypatch.setattr(crosscheck, "run_gpl_worker", lambda *_: pytest.fail("invalid PISA spring case sent"))
    with pytest.raises(ValueError):
        crosscheck.openpile_pisa_spring("base_moment", "cowden_clay", **(PISA_SPRING_CASES[2][2] | change))


@pytest.mark.parametrize("component,model,change", [
    ("distributed_moment", "dunkirk_sand", {"p": 0}),
    ("distributed_moment", "dunkirk_sand", {"X": 33}),
    ("distributed_moment", "dunkirk_sand", {"Dr": 0}),
    ("distributed_moment", "dunkirk_sand", {"Dr": 100}),
    ("distributed_moment", "dunkirk_sand", {"Dr": 100.5}),
    ("distributed_moment", "cowden_clay", {"X": -1}),
    ("distributed_moment", "cowden_clay", {"X": 30 * 8}),  # m_u < 0 below z/D 6.07
    ("base_shear", "dunkirk_sand", {"Dr": -1}),
    ("lateral", "cowden_clay", {}),
    ("base_shear", "bothkennar_clay", {}),
])
def test_pisa_spring_refuses_out_of_domain(monkeypatch, component, model, change):
    monkeypatch.setattr(crosscheck, "run_gpl_worker", lambda *_: pytest.fail("out-of-domain case sent"))
    base = next((a for c, m, a in PISA_SPRING_CASES if (c, m) == (component, model)), PISA_SPRING_CASES[1][2])
    with pytest.raises(ValueError):
        crosscheck.openpile_pisa_spring(component, model, **(base | change))


def test_zero_load_has_zero_moment_but_no_relative_comparison(monkeypatch):
    args = PISA_SPRING_CASES[3][2] | {"p": 0}
    _, moment = crosscheck.pisa_spring_ultimate("distributed_moment", "dunkirk_sand", **args)
    assert moment == 0
    monkeypatch.setattr(crosscheck, "run_gpl_worker", lambda *_: pytest.fail("zero denominator"))
    with pytest.raises(ValueError, match="zero ultimate resistance"):
        crosscheck.pisa_spring_difference("distributed_moment", "dunkirk_sand", **args)


def test_pisa_spring_domain_edges(monkeypatch):
    monkeypatch.setattr(crosscheck, "run_gpl_worker", lambda *_: _spring_reply())
    mt = PISA_SPRING_CASES[3][2]
    for change in ({"Dr": 45}, {"Dr": 90}, {"X": 0}, {"X": 32}, {"X": 0.1 * 3 * 32 / 0.3}, {"p": -500.0}):
        crosscheck.openpile_pisa_spring("distributed_moment", "dunkirk_sand", **(mt | change))
    # A base depth built from decimal steps is on the base for the p-y spring too; just below it is refused.
    from digitalmodel.geotechnical.pisa_py import pisa_dunkirk_sand_py

    py = dict(sigma_v_kpa=320.0, relative_density=0.75, g0_kpa=150_000.0, diameter_m=8.0, embedded_length_m=32.0)
    assert pisa_dunkirk_sand_py(depth_m=0.1 * 3 * 32 / 0.3, **py) == pisa_dunkirk_sand_py(depth_m=32.0, **py)
    with pytest.raises(ValueError):
        pisa_dunkirk_sand_py(depth_m=32.001, **py)


@pytest.mark.parametrize("reply", [
    {}, {"deformation": [0.0, 1.0], "resistance": [0.0, 1.0]},
    {"deformation": [0.0] * 20, "resistance": [0.0] * 20},
    {"deformation": _spring_reply()["deformation"], "resistance": [math.nan] * 20},
])
def test_pisa_spring_refuses_malformed_reply(monkeypatch, reply):
    monkeypatch.setattr(crosscheck, "run_gpl_worker", lambda *_: reply)
    with pytest.raises(RuntimeError):
        crosscheck.openpile_pisa_spring("base_shear", "cowden_clay", **PISA_SPRING_CASES[1][2])


def test_pisa_spring_difference_detects_a_changed_curve(monkeypatch):
    # The ultimate point of the reply is 1 % above digitalmodel's: the difference must show it.
    x_u, y_u = crosscheck.pisa_spring_ultimate("base_shear", "cowden_clay", **PISA_SPRING_CASES[1][2])
    reply = _spring_reply(last=1.01 * y_u)
    reply["deformation"] = [v * x_u for v in reply["deformation"]]
    monkeypatch.setattr(crosscheck, "run_gpl_worker", lambda *_: reply)
    diff = crosscheck.pisa_spring_difference("base_shear", "cowden_clay", **PISA_SPRING_CASES[1][2])
    assert diff["max_abs_difference_over_ultimate"] >= 0.01 - 1e-12
