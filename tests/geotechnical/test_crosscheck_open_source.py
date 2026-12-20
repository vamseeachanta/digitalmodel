"""Cross-checks of digitalmodel pile functions against openpile, groundhog and a
published p-y comparison case.

Published case: University of Florida Bridge Software Institute, "FB-MultiPier
p-y Modeling Comparison: FB-MultiPier vs LPILE", Example 2-3, single 18 in
square precast pile in soft clay (Matlock): P = 10 kips applied 10 ft above
the mudline, 56.7 ft embedded, Cu = 400 psf, gamma = 110 pcf, e50 = 0.02.
The report gives effective diameter Deff = 2(td + tw)/pi for square sections.
Results are read from its Figure 2.3 (plots only): head deflection about
2.0 to 2.1 in, peak moment about 137 kip-ft about 17 to 18 ft below the head.
EI is not printed in the report; this test assumes the gross 18 in square
section (I = 8748 in^4) with E = 4415 ksi (57000 sqrt(6000 psi)), J = 0.5.

Library checks are skipped when openpile or groundhog is not installed; see
the run command in ``digitalmodel.geotechnical.crosscheck``.
"""

import math

import pytest

from digitalmodel.geotechnical.crosscheck import (
    LateralCase,
    axial_clay,
    RP2GEO_SAND_CLASSES,
    axial_sand,
    ours_lateral_head,
    py_spring_table,
    relative_difference,
)

FT, INCH, KIP = 0.3048, 0.0254, 4.4482216152605
PSF, PCF, KSI = 0.04788026, 0.157087464, 6894.757


def example_2_3() -> LateralCase:
    return LateralCase(
        diameter_m=2 * (18 + 18) / math.pi * INCH,
        embedded_length_m=56.7 * FT,
        load_height_m=10 * FT,
        lateral_load_kn=10 * KIP,
        ei_kn_m2=4415 * KSI * 8748 * INCH**4,
        su_kpa=400 * PSF,
        effective_unit_weight_kn_m3=110 * PCF,
        eps50=0.02,
        j=0.5,
    )


def test_ours_matches_published_lpile_example_2_3():
    result = ours_lateral_head(example_2_3())
    head_in = result.head_deflection_m / INCH
    moment_kip_ft = result.max_moment_kn_m / KIP / FT
    depth_ft = result.max_moment_depth_below_head_m / FT
    # Figure readings: 2.0 to 2.1 in, about 137 kip-ft at about 17 to 18 ft.
    assert 1.85 <= head_in <= 2.25
    assert moment_kip_ft == pytest.approx(137, rel=0.05)
    assert 15.5 <= depth_ft <= 19.5


def test_ours_head_deflection_converges_with_mesh():
    coarse = ours_lateral_head(example_2_3(), nodes=121).head_deflection_m
    fine = ours_lateral_head(example_2_3(), nodes=481).head_deflection_m
    assert coarse == pytest.approx(fine, rel=0.01)


def test_py_spring_table_forces_and_shape():
    case = example_2_3()
    table = py_spring_table(case, spacing_m=case.embedded_length_m / 20)
    assert len(table) == 21 and table[0]["depth_m"] == 0
    assert sum(row["tributary_m"] for row in table) == pytest.approx(case.embedded_length_m)
    for row in table:
        forces = [f for _, f in row["points"]]
        assert forces[0] == 0 and all(b >= a for a, b in zip(forces, forces[1:]))
    with pytest.raises(ValueError):
        py_spring_table(case, spacing_m=case.embedded_length_m / 2)


def test_lateral_case_rejects_bad_input():
    with pytest.raises(ValueError):
        LateralCase(0.5, 10, 1, 10, 1e5, -1, 17, 0.02)
    with pytest.raises(ValueError):
        LateralCase(0.5, 10, -1, 10, 1e5, 20, 17, 0.02)


def test_axial_sand_matches_rp2geo_limits_by_hand():
    # Example 2-2 soil (gamma = 110 pcf), 56.7 ft, Deff pile, taken as medium dense sand:
    # beta 0.37, f_lim 81 kPa, Nq 20, q_lim 5 MPa (API RP 2GEO Table 1).
    case = dict(diameter_m=0.5821, length_m=17.282, effective_unit_weight_kn_m3=110 * PCF)
    ours = axial_sand(library="digitalmodel", rp2geo_class="Medium dense", **case)
    z_lim = 81 / (0.37 * 110 * PCF)
    shaft = math.pi * 0.5821 * (0.37 * 110 * PCF * z_lim**2 / 2 + 81 * (17.282 - z_lim))
    base = min(20 * 110 * PCF * 17.282, 5000) * math.pi * 0.5821**2 / 4
    assert ours.shaft_kn == pytest.approx(shaft, rel=1e-3)
    assert ours.base_kn == pytest.approx(base)


def test_axial_rejects_unknown_library():
    with pytest.raises(ValueError):
        axial_clay(diameter_m=1, length_m=10, su_kpa=20, effective_unit_weight_kn_m3=7,
                   library="other")


def test_relative_difference():
    assert relative_difference(110, 100) == pytest.approx(0.1)
    with pytest.raises(ValueError):
        relative_difference(1, 0)


# --- library cross-checks -------------------------------------------------


def test_openpile_lateral_matches_ours_on_example_2_3():
    pytest.importorskip("openpile")
    from digitalmodel.geotechnical.crosscheck import openpile_lateral_head

    case = example_2_3()
    ours, ref = ours_lateral_head(case), openpile_lateral_head(case)
    assert relative_difference(ours.head_deflection_m, ref.head_deflection_m) == pytest.approx(0, abs=0.05)
    assert relative_difference(ours.max_moment_kn_m, ref.max_moment_kn_m) == pytest.approx(0, abs=0.05)


@pytest.mark.parametrize("depth_m", [0.5, 2.0, 5.0, 12.0])
def test_matlock_curve_matches_openpile(depth_m):
    pytest.importorskip("openpile")
    from digitalmodel.geotechnical.crosscheck import matlock_curve_difference

    gamma = 110 * PCF
    diff = matlock_curve_difference(su_kpa=400 * PSF, effective_stress_kpa=gamma * depth_m,
                                    depth_m=depth_m, diameter_m=0.5821, eps50=0.02)
    assert diff < 0.02


def test_axial_clay_matches_groundhog():
    pytest.importorskip("groundhog")
    case = dict(diameter_m=0.5821, length_m=17.282, su_kpa=400 * PSF,
                effective_unit_weight_kn_m3=110 * PCF)
    ours, ref = axial_clay(library="digitalmodel", **case), axial_clay(library="groundhog", **case)
    assert ours.shaft_kn == pytest.approx(ref.shaft_kn, rel=1e-9)
    assert ours.base_kn == pytest.approx(ref.base_kn, rel=1e-9)


def test_groundhog_clay_alpha_is_not_capped_at_one():
    pytest.importorskip("groundhog")
    case = dict(diameter_m=0.5821, length_m=17.282, su_kpa=400 * PSF,
                effective_unit_weight_kn_m3=110 * PCF)
    ours = axial_clay(library="digitalmodel", **case)
    raw = axial_clay(library="groundhog", cap_alpha=False, **case)
    # Normally consolidated soft clay: Su/sigma'v < 0.25 below about 4.4 m, so
    # alpha = 0.5 psi^-0.5 > 1 there. API RP 2GEO limits alpha to 1.0.
    assert raw.shaft_kn > 1.4 * ours.shaft_kn


@pytest.mark.parametrize("length_m", [17.282, 80.0])
@pytest.mark.parametrize("rp2geo_class", RP2GEO_SAND_CLASSES)
def test_axial_sand_matches_groundhog_rp2geo(rp2geo_class, length_m):
    pytest.importorskip("groundhog")
    case = dict(diameter_m=0.5821, length_m=length_m, effective_unit_weight_kn_m3=10.0,
                rp2geo_class=rp2geo_class)
    ours, ref = axial_sand(library="digitalmodel", **case), axial_sand(library="groundhog", **case)
    assert ours.shaft_kn == pytest.approx(ref.shaft_kn, rel=0.005)
    assert ours.base_kn == pytest.approx(ref.base_kn, rel=0.005)


def monopile(load_kn: float) -> LateralCase:
    # Illustrative 8 m monopile, 80 mm wall, steel; uniform clay Su 60 kPa.
    ei = 210e6 * math.pi * (8.0**4 - 7.84**4) / 64
    return LateralCase(8.0, 40.0, 30.0, load_kn, ei, 60.0, 8.0, 0.01, 0.5)


def test_api_table_is_softer_than_matlock_at_small_displacement():
    matlock = ours_lateral_head(monopile(1000))
    table = ours_lateral_head(monopile(1000), curve="api_table")
    # Mudline displacement is about 0.015 y50: the table's straight first
    # segment is about three times softer than the cube-root backbone there.
    assert table.mudline_deflection_m > 2.5 * matlock.mudline_deflection_m
    with pytest.raises(ValueError):
        ours_lateral_head(monopile(1000), curve="pisa")


@pytest.mark.parametrize("load_kn", [1000, 4000])
def test_openpile_monopile_matches_ours_with_same_curve(load_kn):
    pytest.importorskip("openpile")
    from digitalmodel.geotechnical.crosscheck import openpile_lateral_head

    ours = ours_lateral_head(monopile(load_kn), curve="api_table")
    ref = openpile_lateral_head(monopile(load_kn))
    assert relative_difference(ours.mudline_deflection_m, ref.mudline_deflection_m) == pytest.approx(0, abs=0.03)
    assert relative_difference(ours.max_moment_kn_m, ref.max_moment_kn_m) == pytest.approx(0, abs=0.02)
