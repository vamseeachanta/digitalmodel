"""Monopile lateral response after scour against Shen et al. (2023), #5832."""

from dataclasses import replace
from pathlib import Path

import pytest
import yaml

from digitalmodel.geotechnical.monopile_scour_lateral import (
    SHEN_D3,
    build_curves,
    equivalent_depths,
    reese_sand_coefficients,
    response_at_head_displacements,
    solve_head_load,
)
from digitalmodel.geotechnical.py_curves import solve_lateral_pile
from digitalmodel.geotechnical.scour import post_scour_vertical_stress_kpa

DATA = yaml.safe_load(
    (Path(__file__).resolve().parents[2]
     / "data/geotechnical/benchmarks/shen2023_monopile_scour.yaml").read_text()
)
STEPS = DATA["published_with_local_scour"]["steps"]
LOCAL = replace(SHEN_D3, scour_depth_m=4.5, scour_top_width_m=6.0)
GENERAL = replace(SHEN_D3, scour_depth_m=4.5)


def _stress(z, width):
    return post_scour_vertical_stress_kpa(
        depth_below_scour_base_m=z, effective_unit_weight_kn_m3=10.4,
        scour_depth_m=4.5, pile_diameter_m=3.0, top_width_m=width)


def test_general_scour_removes_the_layer():
    assert _stress(2.0, None) == pytest.approx(10.4 * 2.0)


def test_local_scour_stress_is_zero_at_the_base_and_recovers_with_depth():
    assert _stress(0.0, 6.0) == 0.0
    values = [_stress(z, 6.0) for z in (0.5, 2.0, 8.0, 20.0)]
    for z, value in zip((0.5, 2.0, 8.0, 20.0), values):
        assert 10.4 * z < value < 10.4 * (z + 4.5)
    # Far below the hole the full original overburden returns.
    assert _stress(400.0, 6.0) == pytest.approx(10.4 * 404.5, rel=1e-3)


def test_uniform_surcharge_integrates_to_its_value():
    # A hole of vanishing width leaves the full surcharge: the quadrature
    # must return the unit measure of the Boussinesq kernel.
    value = post_scour_vertical_stress_kpa(
        depth_below_scour_base_m=10.0, effective_unit_weight_kn_m3=10.0,
        scour_depth_m=1.0, pile_diameter_m=1e-6, top_width_m=1e-6)
    assert value == pytest.approx(110.0, rel=1e-3)


def test_reese_coefficients_increase_with_friction_angle():
    low, high = reese_sand_coefficients(30.0, 0.4), reese_sand_coefficients(39.0, 0.4)
    assert all(0 < a < b for a, b in zip(low, high))


def test_equivalent_depth_starts_at_the_scour_base():
    first = equivalent_depths(LOCAL)[0]
    assert first == (pytest.approx(7.5), 0.0)


def _force_in_band(run_kn, published_mn):
    """Stated band on head force: -5 % to +10 % of the published value."""
    return 0.95 <= run_kn / (1000 * published_mn) <= 1.10


def test_force_band_is_asymmetric():
    # 19.41 MN: band 18.4395 to 21.351 MN. A -9 % result (17663.1 kN) is outside.
    assert _force_in_band(18439.5 + 0.01, 19.41)
    assert _force_in_band(21351.0 - 0.01, 19.41)
    assert not _force_in_band(17663.1, 19.41)
    assert not _force_in_band(21351.0 + 0.1, 19.41)


def test_local_scour_reproduces_published_head_force_and_rotation():
    """Shen et al. (2023) Figs. 6 and 7, digitised: band -5 %/+10 % on force, +15 % on rotation.

    The agreement holds at the head travel read from Fig. 6 (extrapolated to
    the head), not at the nominal 0.04D steps of Sec. 3.3; see the next test.
    """
    picks = (STEPS[0], STEPS[-1])
    runs = response_at_head_displacements(LOCAL, tuple(s["head_displacement_m"] for s in picks))
    for step, run in zip(picks, runs):
        assert _force_in_band(run.head_force_kn, step["head_force_mn"])
        assert 0.0 < run.soil_top_rotation_rad / step["scour_base_rotation_rad"] - 1 < 0.15
        # Known gap: the p-y model's reverse shear below the rotation point is
        # 1.7-1.9 times the published value (free toe, no base shear).
        assert 1.5 < run.min_shear_kn / 1000 / step["min_shear_mn"] < 2.0


def test_scour_lowers_head_force_at_the_published_travel():
    target = (STEPS[-1]["head_displacement_m"],)
    none, local, general = (response_at_head_displacements(c, target)[0].head_force_kn
                            for c in (SHEN_D3, LOCAL, GENERAL))
    assert general < local < none


def test_nominal_and_read_head_travel_are_kept_apart():
    """Sec. 3.3 nominal head travel is k * 0.04D; Fig. 6 reads 13-62 mm less."""
    nominal = [s["nominal_head_displacement_m"] for s in STEPS]
    assert nominal == pytest.approx([0.12, 0.24, 0.36, 0.48, 0.60])
    gaps = [n - s["head_displacement_m"] for n, s in zip(nominal, STEPS)]
    assert gaps == pytest.approx([0.013, 0.023, 0.036, 0.044, 0.062])
    # At the nominal first step the chain is +18.9 % on 5.77 MN: outside the band.
    first = response_at_head_displacements(LOCAL, (nominal[0],))[0]
    assert first.head_force_kn / 1000 / STEPS[0]["head_force_mn"] - 1 == pytest.approx(0.1888, abs=0.002)
    assert not _force_in_band(first.head_force_kn, STEPS[0]["head_force_mn"])


def test_first_three_nominal_steps_fall_outside_the_force_band():
    """Table 4 caption: rows 1-3 exceed +10 %; at 0.36 m the limit is 1.10 * 13.38 = 14.718 MN."""
    targets = tuple(s["nominal_head_displacement_m"] for s in STEPS)
    runs = response_at_head_displacements(LOCAL, targets)
    assert [_force_in_band(r.head_force_kn, s["head_force_mn"])
            for r, s in zip(runs, STEPS, strict=True)] == [False, False, False, True, True]
    assert runs[2].head_force_kn == pytest.approx(14739.5, abs=1.0)
    assert runs[2].head_force_kn - 1.10 * 13380.0 == pytest.approx(21.5, abs=1.0)


def test_scour_base_depth_matches_yaml():
    note = DATA["published_with_local_scour"]["scour_base_depth_below_head_m"]
    assert note == pytest.approx(3.0 + 4.5) == pytest.approx(LOCAL.soil_top_m)


def test_rotation_at_a_head_on_the_soil_surface_uses_a_one_sided_slope():
    case = replace(SHEN_D3, head_above_mudline_m=0.0)
    depths, curves = mesh = build_curves(case)
    run = solve_head_load(case, 1000.0, mesh=mesh)
    y = solve_lateral_pile(
        depths_m=depths, ei_kn_m2=case.ei_kn_m2, curves=curves, head_shear_kn=1000.0,
        displacement_tolerance_m=1e-6, force_tolerance_kn=1e-3, max_iterations=500, relaxation=1.0,
    ).displacements_m
    h = depths[1] - depths[0]
    expected = (3 * y[0] - 4 * y[1] + y[2]) / (2 * h)
    assert expected > 0
    assert run.soil_top_rotation_rad == pytest.approx(expected, rel=1e-3)
    assert run.original_mudline_rotation_rad == pytest.approx(expected, rel=1e-3)


@pytest.mark.parametrize("targets", [(0.107, 0.106995), (0.107, 0.107), (0.1, float("nan"))])
def test_requested_targets_must_increase(targets):
    with pytest.raises(ValueError):
        response_at_head_displacements(SHEN_D3, targets)


def test_table5_load_basis_is_the_last_nominal_step():
    """Shen Sec. 3.4 derives Table 5 P at a head displacement of 0.2D = 0.600 m."""
    basis = DATA["published_with_local_scour"]["table5_head_displacement_m"]
    assert basis == pytest.approx(0.2 * 3.0) == pytest.approx(STEPS[-1]["nominal_head_displacement_m"])


@pytest.mark.parametrize("key", ["head_displacement_m", "nominal_head_displacement_m"])
def test_table5_comparison_holds_at_035_but_not_at_016(key):
    """Shen Table 5 (z/L_scour, L_scour = 24 - 4.5 = 19.5 m, z from the scour base).

    Table 5 is stated at 0.2D = 0.600 m head travel (Sec. 3.4); the Fig. 6 reading
    of that step is 0.538 m. At both, the chain's reaction at 0.35 (14.325 m below
    the head) exceeds the FE 2.90 MN/m and at 0.16 (10.62 m) it is below the FE 5.53 MN/m.
    """
    np = pytest.importorskip("numpy")
    run = response_at_head_displacements(LOCAL, (STEPS[-1][key],))[0]
    depths, curves = build_curves(LOCAL)
    p = solve_lateral_pile(
        depths_m=depths, ei_kn_m2=LOCAL.ei_kn_m2, curves=curves, head_shear_kn=run.head_force_kn,
        displacement_tolerance_m=1e-6, force_tolerance_kn=1e-2, max_iterations=500, relaxation=1.0,
    ).soil_reaction_kn_m
    table5 = {row["z_over_l_scour"]: row for row in DATA["published_with_local_scour"]["table5"]}
    reaction = {z: float(np.interp(7.5 + z * 19.5, depths, p)) / 1000 for z in (0.16, 0.35)}
    assert reaction[0.16] == pytest.approx(2.64, abs=0.01)
    assert reaction[0.35] == pytest.approx(4.76, abs=0.01)
    assert reaction[0.16] < table5[0.16]["fe_p_mn_m"]
    assert reaction[0.35] > table5[0.35]["fe_p_mn_m"]


# --- Step 5 of #5832: head stiffness against scour depth over diameter ---

STIFF_FORCE_KN = 5000.0


def test_stiffness_table_row_zero_is_the_unscoured_pile():
    from digitalmodel.geotechnical.monopile_scour_lateral import head_stiffness_vs_scour

    rows = head_stiffness_vs_scour(SHEN_D3, (0.0, 0.5), head_force_kn=STIFF_FORCE_KN)
    base = solve_head_load(SHEN_D3, STIFF_FORCE_KN)
    assert rows[0].scour_depth_m == 0.0
    assert rows[0].head_displacement_m == pytest.approx(base.head_displacement_m, rel=1e-12)
    assert rows[0].secant_stiffness_kn_m == pytest.approx(STIFF_FORCE_KN / base.head_displacement_m)
    assert rows[0].stiffness_ratio == 1.0


def test_stiffness_falls_with_general_scour_and_matches_a_direct_run():
    from digitalmodel.geotechnical.monopile_scour_lateral import head_stiffness_vs_scour

    rows = head_stiffness_vs_scour(SHEN_D3, (0.5, 1.0, 1.5), head_force_kn=STIFF_FORCE_KN)
    # Baseline is solved even when S/D = 0 is not requested.
    assert [r.scour_to_diameter for r in rows] == [0.5, 1.0, 1.5]
    ratios = [r.stiffness_ratio for r in rows]
    assert 1.0 > ratios[0] > ratios[1] > ratios[2] > 0.0
    direct = solve_head_load(GENERAL, STIFF_FORCE_KN)
    assert rows[2].scour_depth_m == pytest.approx(4.5)
    assert rows[2].head_displacement_m == pytest.approx(direct.head_displacement_m, rel=1e-12)
    base = solve_head_load(SHEN_D3, STIFF_FORCE_KN)
    assert rows[2].stiffness_ratio == pytest.approx(base.head_displacement_m / direct.head_displacement_m)


def test_local_scour_hole_is_stiffer_than_general_scour_at_shen_geometry():
    from digitalmodel.geotechnical.monopile_scour_lateral import head_stiffness_vs_scour

    (local,) = head_stiffness_vs_scour(SHEN_D3, (1.5,), head_force_kn=STIFF_FORCE_KN,
                                       top_width_to_scour_depth=6.0 / 4.5)
    (general,) = head_stiffness_vs_scour(SHEN_D3, (1.5,), head_force_kn=STIFF_FORCE_KN)
    direct = solve_head_load(LOCAL, STIFF_FORCE_KN)
    assert local.head_displacement_m == pytest.approx(direct.head_displacement_m, rel=1e-12)
    assert general.stiffness_ratio < local.stiffness_ratio < 1.0


def test_stiffness_table_accepts_numpy_integer_ratios():
    import numpy as np

    from digitalmodel.geotechnical.monopile_scour_lateral import head_stiffness_vs_scour

    as_int = head_stiffness_vs_scour(SHEN_D3, np.array([0, 1], dtype=np.int32),
                                     head_force_kn=np.int32(5000))
    as_float = head_stiffness_vs_scour(SHEN_D3, (0.0, 1.0), head_force_kn=STIFF_FORCE_KN)
    assert [type(r.scour_to_diameter) for r in as_int] == [float, float]
    assert [r.secant_stiffness_kn_m for r in as_int] == pytest.approx(
        [r.secant_stiffness_kn_m for r in as_float], rel=1e-12)


@pytest.mark.parametrize("ratios", [
    (), (float("nan"),), (-0.5,), (float("inf"),), (1.0, 0.5), (0.5, 0.5),
    (True,), ("1",), (24.0 / 3.0,),
])
def test_stiffness_table_refuses_bad_ratios(ratios):
    from digitalmodel.geotechnical.monopile_scour_lateral import head_stiffness_vs_scour

    with pytest.raises(ValueError):
        head_stiffness_vs_scour(SHEN_D3, ratios, head_force_kn=STIFF_FORCE_KN)


@pytest.mark.parametrize("force", [float("nan"), 0.0, -1.0, float("inf"), True, None])
def test_stiffness_table_refuses_bad_force(force):
    from digitalmodel.geotechnical.monopile_scour_lateral import head_stiffness_vs_scour

    with pytest.raises(ValueError):
        head_stiffness_vs_scour(SHEN_D3, (0.5,), head_force_kn=force)


@pytest.mark.parametrize("width", [float("nan"), 0.0, -1.0, float("inf"), True])
def test_stiffness_table_refuses_bad_hole_width(width):
    from digitalmodel.geotechnical.monopile_scour_lateral import head_stiffness_vs_scour

    with pytest.raises(ValueError):
        head_stiffness_vs_scour(SHEN_D3, (0.5,), head_force_kn=STIFF_FORCE_KN,
                                top_width_to_scour_depth=width)


def test_stiffness_table_refuses_a_case_that_already_has_scour():
    from digitalmodel.geotechnical.monopile_scour_lateral import head_stiffness_vs_scour

    with pytest.raises(ValueError, match="unscoured"):
        head_stiffness_vs_scour(LOCAL, (0.5,), head_force_kn=STIFF_FORCE_KN)


def test_benchmark_records_that_no_moment_is_published_for_the_scour_cases():
    moment = DATA["moment_profile_published"]
    assert moment["scour_cases"] is False
    assert moment["validation_case_only"]["figure"] == "4b"
    assert moment["validation_case_only"]["head_load_kn"] == pytest.approx(272.16)


def test_docs_limits_match_the_merged_scope():
    page = (Path(__file__).resolve().parents[2]
            / "docs/domains/geotechnical/monopile-scour-lateral.md").read_text()
    limits = page.split("## Limits", 1)[1]
    assert "step 5) remain open" not in limits
    assert "head_stiffness_vs_scour" in limits
    assert "Fig. 4b" in limits
