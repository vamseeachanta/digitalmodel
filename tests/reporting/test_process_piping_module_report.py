# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand checks and delivery integrity of the process_piping module report (#7112).

Expected values are the closed forms H1 to H7 of the report, section 5,
never builder output. Revision B adds H6 and H7 (pressure.py); revision C
adds H8 to H12 (line_sizing.py); revision D adds H13 (reverse_osmosis.py);
revision E adds H14 (b31_wall_thickness.py); revision F adds H15
(flange_rating.py) and H16 (bolting.py).
"""
import copy
import hashlib
import importlib.util
import json
import math
from dataclasses import replace
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_process_piping_module_report.py"
REPORT = ROOT / "docs/reports/modules/process_piping"
EXACT = {"rel": 1e-9, "abs": 0}
G = 9.80665


def builder():
    spec = importlib.util.spec_from_file_location("process_piping_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def assert_hand_values(data):
    # H1: 64 / Re.
    assert data["laminar_friction_factor"] == pytest.approx(0.064, **EXACT)
    # H2: K V^2 / (2 g).
    assert data["minor_loss_head_m"] == pytest.approx(0.5 * 4.0 / (2 * G), **EXACT)
    # H3: fixed f = 0.02, L/D = 1000, K = 2, Q = 0.01 m3/s.
    v = 0.01 / (math.pi * 0.1**2 / 4)
    vh = v * v / (2 * G)
    pf = data["fixed_f_pipe"]
    assert pf["velocity_m_s"] == pytest.approx(v, **EXACT)
    assert pf["friction_head_m"] == pytest.approx(0.02 * 1000 * vh, **EXACT)
    assert pf["minor_head_m"] == pytest.approx(2.0 * vh, **EXACT)
    assert pf["head_loss_m"] == pytest.approx(22.0 * vh, **EXACT)
    assert pf["slope_s_m2"] == pytest.approx(2 * 22.0 * vh / 0.01, **EXACT)
    # H4: (101325 - 2339) / (998 g) + 2.0 - 0.5; accepted against 1.1 x 3.0.
    npsha = (101325.0 - 2339.0) / (998.0 * G) + 2.0 - 0.5
    assert data["npsh"]["npsha_m"] == pytest.approx(npsha, **EXACT)
    assert data["npsh"]["npsha_m"] == pytest.approx(11.614, abs=5e-4)
    assert data["npsh"]["margin_m"] == pytest.approx(npsha - 3.0, **EXACT)
    assert data["npsh"]["acceptable"] is True
    # F11: overflowing pump-suction and TDH inputs are refused with ValueError.
    f11 = data["f11_refusals"]
    assert f11["npsha_huge_height"].startswith("ValueError: surface_height_m")
    assert f11["tdh_huge_velocity"].startswith("ValueError: velocity_head_m overflowed")
    # F12: an overflowing bolt count or bolt-up result is refused with ValueError.
    bo = data["bolting"]
    assert bo["f12_huge_bolt_count"] == "ValueError: bolt_count is too large for a float"
    assert bo["f12_subnormal_gasket_area"].startswith("ValueError: assembly gasket stress overflowed")
    # F13: an overflowing line-sizing result is refused with ValueError.
    f13 = data["line_sizing"]["f13_refusals"]
    assert f13["long_line"].startswith("ValueError: pressure_drop_pa overflowed a float (inf)")
    assert f13["tiny_flow"].startswith("ValueError: pressure_drop_pa overflowed a float (nan)")
    # F14: an overflowing or underflowing pressure-design result is refused with ValueError.
    f14 = data["pressure"]["f14_refusals"]
    assert f14["huge_pipe"] == "ValueError: outer radius squared overflows a float"
    assert f14["tiny_pipe"] == "ValueError: outer radius squared underflows a float"
    assert f14["tiny_design_allowable"] == "ValueError: required test pressure overflows a float"
    assert f14["underflowing_se"] == "ValueError: allowable_stress_pa: S*E*W underflows a float"
    # H5: 500000 / (1000 g) + 20 + 4.
    tdh = data["tdh"]
    assert tdh["pressure_head_m"] == pytest.approx(500000.0 / (1000.0 * G), **EXACT)
    assert tdh["tdh_m"] == pytest.approx(500000.0 / (1000.0 * G) + 24.0, **EXACT)
    assert tdh["tdh_m"] == pytest.approx(74.986, abs=5e-4)
    # F1: equivalent factor NaN, slope finite, no exception.
    assert data["f1_probe"] == {"equivalent_factor_is_nan": True, "slope_finite": True}


def lame_limits(outside_diameter, wall, yield_stress, other_longitudinal=0.0):
    """Inner-surface Lame hoop and closed-end longitudinal pressure limits, Pa."""
    ro = outside_diameter / 2
    ri = ro - wall
    metal = ro * ro - ri * ri
    return (yield_stress * metal / (ro * ro + ri * ri),
            (yield_stress - abs(other_longitudinal)) * metal / (ri * ri))


def assert_pressure_values(data):
    """Revision B, pressure.py: H6 wall thickness and H7 hydrostatic test target."""
    p = data["pressure"]
    # H6: t = P D / [2 (S E W + P Y)], P 5 MPa, D 0.1683 m, S 138 MPa, E = W = 1, Y 0.4.
    t = 5e6 * 0.1683 / (2 * (138e6 + 5e6 * 0.4))
    assert p["thickness"]["pressure_thickness_m"] == pytest.approx(t, **EXACT)
    assert p["thickness"]["pressure_thickness_m"] == pytest.approx(3.005e-3, abs=5e-7)
    # tm = t + c (1.5 mm); ordered nominal = tm / (1 - 0.125).
    assert p["thickness"]["minimum_finished_thickness_m"] == pytest.approx(t + 1.5e-3, **EXACT)
    assert p["thickness"]["minimum_nominal_thickness_m"] == pytest.approx(
        (t + 1.5e-3) / 0.875, **EXACT)
    assert p["thickness"]["minimum_nominal_thickness_m"] == pytest.approx(5.149e-3, abs=5e-7)
    # P / (S E) = 55.2 / 138 = 0.4 > 0.385: special consideration, refused.
    assert p["special_consideration_refused"] is True
    # H7: required 1.5 P St / S = 1.5 x 5 x 138 / 115 = 9.0 MPa (design hotter than test).
    for name, wall, reduced in (("thick_wall", 5e-3, False), ("thin_wall", 2e-3, True)):
        h = p["hydrotest"][name]
        limit = min(lame_limits(0.1683, wall, 241e6))
        assert h["required_pressure_pa"] == pytest.approx(9.0e6, **EXACT), name
        assert h["yield_pressure_limit_pa"] == pytest.approx(limit, **EXACT), name
        assert h["target_pressure_pa"] == pytest.approx(min(9.0e6, limit), **EXACT), name
        assert h["reduced_for_yield"] is reduced, name
        assert h["component_limit_satisfied"] is True, name
    assert p["hydrotest"]["thin_wall"]["target_pressure_pa"] == pytest.approx(5.796e6, abs=5e2)


def swamee_jain(reynolds, relative_roughness):
    """Darcy f, Swamee and Jain (1976), written out here, not imported."""
    return 0.25 / math.log10(relative_roughness / 3.7 + 5.74 / reynolds**0.9) ** 2


def bore(od_in, wall_in):
    """Catalog inside diameter, m, from the B36.10M OD and wall in inches."""
    return (od_in - 2 * wall_in) * 0.0254


def assert_line_sizing_values(data):
    """Revision C, line_sizing.py: H8 to H12."""
    ls = data["line_sizing"]
    limit = 10 * 0.3048
    assert ls["general_water_limit_m_s"] == pytest.approx(limit, **EXACT)
    # H8: water, Q 0.02 m3/s, NPS 4 Sch 40 (OD 4.500 in, wall 0.237 in).
    d = bore(4.500, 0.237)
    v = 0.02 / (math.pi * d * d / 4)
    re = 998.0 * v * d / 1.0e-3
    f = swamee_jain(re, 4.5e-5 / d)
    dp = (f * 100.0 / d + 2.0) * 998.0 * v * v / 2 + 998.0 * G * 5.0
    w = ls["water_nps4"]
    assert w["inner_diameter_m"] == pytest.approx(d, **EXACT)
    assert w["velocity_m_s"] == pytest.approx(v, **EXACT)
    assert w["velocity_m_s"] == pytest.approx(2.435, abs=5e-4)
    assert w["reynolds"] == pytest.approx(re, **EXACT)
    assert w["friction_factor"] == pytest.approx(f, **EXACT)
    assert w["pressure_drop_pa"] == pytest.approx(dp, **EXACT)
    assert w["within_velocity_limit"] is True
    # H9: NPS 3 (bore 3.068 in) and 3.5 (3.548 in) exceed 3.048 m/s; NPS 4 is selected.
    for name, od, wall in (("nps3", 3.500, 0.216), ("nps3_5", 4.000, 0.226)):
        db = bore(od, wall)
        assert ls["rejected_velocity_m_s"][name] == pytest.approx(
            0.02 / (math.pi * db * db / 4), **EXACT), name
        assert ls["rejected_velocity_m_s"][name] > limit, name
    assert ls["selected_nps"] == 4.0
    # H10: two-phase, Ve = 0.3048 C / sqrt(rho / 16.01846337396), C 100, rho 100 kg/m3.
    ve = 0.3048 * 100.0 / math.sqrt(100.0 / 16.01846337396)
    tp = ls["two_phase_nps4"]
    assert tp["erosional_velocity_m_s"] == pytest.approx(ve, **EXACT)
    assert tp["erosional_velocity_m_s"] == pytest.approx(12.199, abs=5e-4)
    assert tp["velocity_m_s"] == pytest.approx(0.05 / (math.pi * d * d / 4), **EXACT)
    assert tp["within_velocity_limit"] is True
    # H11: gas, Q 0.05 m3/s at 5 MPa abs, 50 kg/m3, 1.2e-5 Pa s, L 1000 m; dp/p1 <= 0.10.
    v1 = 0.05 / (math.pi * d * d / 4)
    f1 = swamee_jain(50.0 * v1 * d / 1.2e-5, 4.5e-5 / d)
    dp1 = f1 * 1000.0 / d * 50.0 * v1 * v1 / 2
    g1 = ls["gas_low_drop"]
    assert g1["method"] == "inlet_density"
    assert dp1 / 5e6 <= 0.10
    assert g1["pressure_drop_pa"] == pytest.approx(dp1, **EXACT)
    assert g1["outlet_pressure_pa_abs"] == pytest.approx(5e6 - dp1, **EXACT)
    assert g1["velocity_m_s"] == pytest.approx(v1 * 5e6 / (5e6 - dp1), **EXACT)
    # H12: Q 0.1 m3/s; inlet-density dp/p1 > 0.10, so the outlet satisfies
    # p1^2 - p2^2 = G^2 (p1/rho1) (R + 2 ln(p1/p2)), R = f L / D.
    v2 = 0.1 / (math.pi * d * d / 4)
    f2 = swamee_jain(50.0 * v2 * d / 1.2e-5, 4.5e-5 / d)
    r = f2 * 1000.0 / d
    assert r * 50.0 * v2 * v2 / 2 / 5e6 > 0.10
    g2 = ls["gas_isothermal"]
    assert g2["method"] == "isothermal"
    p2 = g2["outlet_pressure_pa_abs"]
    lhs = 5e6**2 - p2**2
    rhs = (50.0 * v2) ** 2 * (5e6 / 50.0) * (r + 2 * math.log(5e6 / p2))
    assert lhs == pytest.approx(rhs, rel=1e-9)
    assert g2["velocity_m_s"] == pytest.approx(v2 * 5e6 / p2, **EXACT)
    assert ls["bare_string_schedule_refused"] is True


def osmotic_bar(concentration):
    """Ideal van 't Hoff pi = i C R T in bar, i = 2, T = 25 degC, written out here."""
    return 2.0 * concentration * 8.314462618 * (25.0 + 273.15) / 1e5


def assert_ro_values(data):
    """Revision D, reverse_osmosis.py: H13 stage screen and the F3, F4 refusals."""
    ro = data["reverse_osmosis"]
    st = ro["stage"]
    # H13: Qf 100, Qp 40 m3/h; Cf 600 mol/m3; SP 0.005; Pf 60, dP 1, Pp 0.5 bar; A 2000 m2.
    cp, dc = 0.005 * 600.0, 600.0 * 0.995 * 100.0 / 60.0
    assert st["recovery"] == pytest.approx(0.4, **EXACT)
    assert st["concentrate_flow_m3_h"] == pytest.approx(60.0, **EXACT)
    assert st["permeate_concentration_mol_m3"] == pytest.approx(3.0, **EXACT)
    assert st["concentrate_concentration_mol_m3"] == pytest.approx(cp + dc, **EXACT)
    assert st["concentrate_concentration_mol_m3"] == pytest.approx(998.0, **EXACT)
    assert st["feed_osmotic_bar"] == pytest.approx(osmotic_bar(600.0), **EXACT)
    assert st["concentrate_osmotic_bar"] == pytest.approx(osmotic_bar(998.0), **EXACT)
    ndp = 60.0 - 0.5 - 0.5 - osmotic_bar((600.0 * 0.995 + dc) / 2)
    exit_dp = 60.0 - 1.0 - 0.5 - osmotic_bar(dc)
    assert st["net_driving_pressure_bar"] == pytest.approx(ndp, **EXACT)
    assert st["exit_driving_pressure_bar"] == pytest.approx(exit_dp, **EXACT)
    assert st["flux_lmh"] == pytest.approx(20.0, **EXACT)
    assert st["specific_flux_lmh_bar"] == pytest.approx(20.0 / ndp, **EXACT)
    assert st["feasible"] is True
    assert ro["f3_huge_integer"] == "ValueError: feed_flow_m3_h is too large for a float"
    assert ro["f4_osmotic_overflow"].startswith("ValueError: osmotic pressure overflowed")
    assert ro["f4_flux_overflow"].startswith("ValueError: flux_lmh overflowed")


def assert_b31_values(data):
    """Revision E, b31_wall_thickness.py: H14 four-code wall and the F5, F6 refusals."""
    bw = data["b31_wall"]
    r = {x["code"]: x for x in bw["results"]}
    assert list(r) == ["ASME B31.1", "ASME B31.3", "ASME B31.4", "ASME B31.8"]
    pd = 10e6 * 0.27305
    t_power = pd / (2 * (130e6 * 1.0 * 1.0 + 10e6 * 0.4))
    for code in ("ASME B31.1", "ASME B31.3"):
        assert r[code]["pressure_design_thickness_m"] == pytest.approx(t_power, **EXACT)
        assert r[code]["minimum_thickness_m"] == pytest.approx(t_power + 3e-3, **EXACT)
        assert r[code]["nominal_thickness_m"] == pytest.approx((t_power + 3e-3) / 0.875, **EXACT)
        assert r[code]["mill_tolerance_applied"] is True
    t4 = pd / (2 * 0.72 * 1.0 * 358e6)
    t8 = pd / (2 * 358e6 * 0.60 * 1.0 * 1.0)
    assert r["ASME B31.4"]["pressure_design_thickness_m"] == pytest.approx(t4, **EXACT)
    assert r["ASME B31.4"]["nominal_thickness_m"] == pytest.approx(t4 + 3e-3, **EXACT)
    assert r["ASME B31.8"]["pressure_design_thickness_m"] == pytest.approx(t8, **EXACT)
    assert r["ASME B31.8"]["nominal_thickness_m"] == pytest.approx(t8 + 3e-3, **EXACT)
    assert r["ASME B31.4"]["mill_tolerance_applied"] is False
    assert bw["governing_code"] == "ASME B31.1"
    assert bw["governing_nominal_thickness_m"] == pytest.approx((t_power + 3e-3) / 0.875, **EXACT)
    assert bw["thinnest_nominal_thickness_m"] == pytest.approx(t4 + 3e-3, **EXACT)
    assert round(r["ASME B31.1"]["nominal_thickness_m"] * 1e3, 3) == 15.072
    assert bw["f5_huge_integer"] == "ValueError: smys_pa is too large for a float"
    assert bw["f6_wrong_block"].startswith("ValueError: b31_4 must be a LiquidPipeline")


PSI_PA = 6894.757293168


def assert_flange_bolting_values(data):
    """Revision F: H15 flange rating on a synthetic table and H16 bolt-up."""
    fl = data["flange"]
    # H15: Class 150 at 250 F, halfway between 260 psig (200 F) and 220 psig (300 F).
    assert fl["rated_150_250f_psig"] == pytest.approx(260.0 + (220.0 - 260.0) * 0.5, **EXACT)
    sel = fl["selection"]
    assert [c["pressure_class"] for c in sel["checks"]] == [150, 300]
    assert sel["checks"][0]["rated_pressure_psig"] == pytest.approx(240.0, **EXACT)
    assert sel["checks"][0]["utilisation"] == pytest.approx(250.0 / 240.0, **EXACT)
    assert sel["checks"][0]["passes"] is False
    assert sel["checks"][1]["rated_pressure_psig"] == pytest.approx(640.0 - 20.0, **EXACT)
    assert sel["checks"][1]["utilisation"] == pytest.approx(250.0 / 620.0, **EXACT)
    assert sel["checks"][1]["passes"] is True
    assert sel["lowest_passing_class"] == 300
    # Shell test 1.5 x 100 F rating, up to the next 25 psi: 450 kept, 1065 -> 1075.
    s150, s300 = fl["shell_150"], fl["shell_300"]
    assert s150["unrounded_psig"] == pytest.approx(450.0, **EXACT)
    assert s150["shell_test_psig"] == 450.0
    assert s300["unrounded_psig"] == pytest.approx(1.5 * 710.0, **EXACT)
    assert s300["shell_test_psig"] == 1075.0
    assert s300["shell_test_pa"] == pytest.approx(1075.0 * PSI_PA, **EXACT)
    r = fl["refusals"]
    assert r["above_top"].startswith("ValueError: 450 F is above the highest tabulated temperature 400 F")
    assert r["below_minus_20"].startswith("ValueError: -30 F is below -20 F")
    assert r["missing_class"].startswith("ValueError: Class 600 is not in the table")
    assert r["f7_fractional_class"] == "ValueError: pressure class 150.5 must be a positive integer such as 150"
    assert r["f8_huge_integer"] == "ValueError: temperature_f is too large for a float"
    assert r["f9_row_not_mapping"].startswith("ValueError: Class 150 row must be a mapping")
    # H16: F = n Ab Sb = 8 x 1e-4 x 300e6; torque K (F/n) d; Appendix O and 2 screens.
    bo = data["bolting"]
    ok, low = bo["retained_0_8"], bo["retained_0_1"]
    load = 8 * 1e-4 * 300e6
    end = 2e6 * math.pi * 0.1 ** 2 / 4
    wm2 = math.pi * 0.008 * 0.12 * 20e6
    wm1 = math.pi * 0.12 ** 2 * 2e6 / 4 + 2 * math.pi * 0.008 * 0.12 * 3.0 * 2e6
    for case, phi in ((ok, 0.8), (low, 0.1)):
        assert case["assembly_load_n"] == pytest.approx(load, **EXACT)
        assert case["torque_per_bolt_nm"] == pytest.approx(0.2 * load / 8 * 0.016, **EXACT)
        assert case["assembly_gasket_stress_pa"] == pytest.approx(load / 4e-3, **EXACT)
        assert case["residual_gasket_stress_pa"] == pytest.approx((phi * load - end) / 4e-3, **EXACT)
        assert case["seating_design_load_n"] == pytest.approx(wm2, **EXACT)
        assert case["operating_design_load_n"] == pytest.approx(wm1, **EXACT)
    assert all(ok["checks"].values())
    assert {k for k, v in low["checks"].items() if not v} == {"operating_gasket", "appendix2_operating"}
    passes = bo["passes_8_bolts"]
    assert [p["target_fraction"] for p in passes] == [0, 0.3, 0.6, 1, 1]
    assert passes[0]["bolt_order"] == [1, 5, 3, 7, 2, 6, 4, 8]
    assert passes[-1]["bolt_order"] == list(range(1, 9)) and passes[-1]["repeat_until_stable"] is True
    assert bo["bolt_count_6"].startswith("ValueError: supported bolt counts are 4, 8, 12, 16 and 32")


def test_wrong_flange_value_fails_hand_checks(tmp_path):
    data = copy.deepcopy(builder().calculate(tmp_path / "calc"))
    data["flange"]["selection"]["checks"][1]["rated_pressure_psig"] *= 1.001
    with pytest.raises(AssertionError):
        assert_flange_bolting_values(data)


def test_public_functions_match_hand_values(tmp_path):
    data = builder().calculate(tmp_path / "calc")
    assert_hand_values(data)
    assert_pressure_values(data)
    assert_line_sizing_values(data)
    assert_ro_values(data)
    assert_b31_values(data)
    assert_flange_bolting_values(data)


def test_delivered_results_match_hand_values():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    assert_hand_values(data)
    assert_pressure_values(data)
    assert_line_sizing_values(data)
    assert_ro_values(data)
    assert_b31_values(data)
    assert_flange_bolting_values(data)


def test_wrong_b31_value_fails_hand_checks(tmp_path):
    data = copy.deepcopy(builder().calculate(tmp_path / "calc"))
    data["b31_wall"]["results"][3]["nominal_thickness_m"] *= 1.001
    with pytest.raises(AssertionError):
        assert_b31_values(data)


def test_wrong_ro_value_fails_hand_checks(tmp_path):
    data = copy.deepcopy(builder().calculate(tmp_path / "calc"))
    data["reverse_osmosis"]["stage"]["exit_driving_pressure_bar"] = 9.168755111821667 + 0.5
    with pytest.raises(AssertionError):
        assert_ro_values(data)


def test_wrong_line_sizing_value_fails_hand_checks(tmp_path):
    data = copy.deepcopy(builder().calculate(tmp_path / "calc"))
    data["line_sizing"]["water_nps4"]["pressure_drop_pa"] *= 1.001
    with pytest.raises(AssertionError):
        assert_line_sizing_values(data)


def test_wrong_pressure_value_fails_hand_checks(tmp_path):
    data = copy.deepcopy(builder().calculate(tmp_path / "calc"))
    data["pressure"]["thickness"]["minimum_nominal_thickness_m"] *= 1.001
    with pytest.raises(AssertionError):
        assert_pressure_values(data)


def test_regenerated_wrong_value_fails_hand_checks(tmp_path, monkeypatch):
    module = builder()
    original = module.calculate

    def wrong(scratch):
        data = copy.deepcopy(original(scratch))
        data["tdh"]["tdh_m"] = 70.986
        return data

    monkeypatch.setattr(module, "calculate", wrong)
    module.build(tmp_path / "scratch", tmp_path / "out")
    with pytest.raises(AssertionError):
        assert_hand_values(json.loads((tmp_path / "out/results.json").read_text(encoding="utf-8")))


def test_scratch_in_checkout_is_refused():
    with pytest.raises(ValueError, match="outside the checkout"):
        builder().calculate(ROOT / "scratch-in-checkout")


def test_delivery_rebuilds_byte_identical_with_valid_links(tmp_path):
    module = builder()
    module.kit.check_delivery(module.SPEC, module.build, tmp_path)


def test_reviewed_revision_holds_the_bound_source_bytes():
    # Main holds the reviewed baseline. The delivery check also verifies
    # every current digest against the checkout that builds the report.
    module = builder()
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    reviewed = manifest["reviewed_sources"]
    sources = module.kit.all_sources(module.SPEC)
    assert set(reviewed) == set(sources)
    assert manifest["changed_since_review"] == [
        "src/digitalmodel/process_piping/floater_screen.py",
        "src/digitalmodel/process_piping/hydraulics.py",
        module.SPEC.report_test,
    ]
    current = manifest["sources"]
    assert sorted(p for p in reviewed if reviewed[p] != current[p]) == manifest["changed_since_review"]
    assert current["src/digitalmodel/process_piping/hydraulics.py"] == (
        "1332d608d825a4db7138ceb5b740f3a2b1607726bb59a13a074999ec31f06887")
    for path, digest in current.items():
        assert hashlib.sha256((ROOT / path).read_bytes()).hexdigest() == digest, path
    try:
        module.kit.check_reviewed_revision(
            replace(module.SPEC, sources=sources), dict(manifest, sources=reviewed)
        )
    except LookupError as error:
        pytest.skip(str(error))


def test_missing_reviewed_revision_stops_before_delivery(tmp_path, monkeypatch):
    module = builder()
    monkeypatch.setattr(module, "SPEC", replace(module.SPEC, reviewed_revision="0" * 40))
    output = tmp_path / "report"
    with pytest.raises(RuntimeError, match="Cannot read reviewed source"):
        module.build(tmp_path / "scratch", output)
    assert not output.exists()


def test_revision_af_follows_h18_correction():
    changes = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    assert [row["revision"] for row in changes[-2:]] == ["AE", "AF"]
    assert "H18" in changes[-2]["change"]
    assert "floater" in changes[-1]["change"]
    for name in ("README.md", "index.html"):
        assert "Revision AF" in (REPORT / name).read_text(encoding="utf-8")


def test_not_evaluated_list_does_not_contradict_the_net1_check():
    """After-merge read of #7623: H17 checks solve_network on the Net1 loops, so the
    general NOT_EVALUATED list must not also list the network solver against a
    published loop example. Net1 publishes inputs only, so what stays open is a
    comparison with published loop results."""
    html = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "the network solver against a published loop example" not in html
    assert ("the network solver against published loop results (Net1 is checked "
            "against an EPANET 2.2 run, H17)") in html


@pytest.mark.parametrize("label, expected", [
    ("Water Darcy f, Swamee-Jain", 0.01824873233),  # H8
    ("Net1 largest relative flow difference", abs(0.002830999857553 / 0.002829931 - 1)),
    ("Net1 largest head difference", 0.002290422),  # H17, node 32
])
def test_review_282_small_table_values(label, expected):
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    cell = page.split(f"<td>{label}</td><td>", 1)[1].split("</td>", 1)[0]
    assert float(cell) == pytest.approx(expected, rel=1e-6)
