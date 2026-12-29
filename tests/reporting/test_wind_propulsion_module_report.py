# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand checks and delivery integrity of the wind_propulsion module report (#7994).

Expected values are the hand calculations H1 to H11 of the report, section 5,
never builder output.
"""
import copy
import csv
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_wind_propulsion_module_report.py"
REPORT = ROOT / "docs/reports/modules/wind_propulsion"
EXACT = {"rel": 1e-12, "abs": 0}
MATRIX_CSV = ROOT / "src/digitalmodel/wind_propulsion/data/imo_circ896_global_wind_matrix.csv"


def hand_matrix():
    """H10, independent of ``performance``: the CSV read here, bin centre
    lower + 0.5 m/s, U = U10 3^(1/9) at 30 m, V = 0.5144 x 12 m/s and, in
    closed form, X = 0.6125 x 1000 AWS (1.5 U |sin TWA| - 0.3 (V + U cos TWA))
    [N], zero above AWS 25 m/s and capped at R(V) = 360 + 140 (V - 6) kN."""
    v = 0.5144 * 12.0
    cap = 360.0 + 140.0 * (v - 6.0)
    cells = []
    with MATRIX_CSV.open(encoding="utf-8") as fh:
        for row in csv.DictReader(fh):
            u10 = float(row["lower_mps"]) + 0.5
            u = u10 * 3.0 ** (1.0 / 9.0)
            for key, value in row.items():
                if not key.startswith("a"):
                    continue
                angle = int(key[1:])
                # Evaluate mirror cells at the same angle to avoid trig roundoff.
                twa = math.radians(min(angle, 360 - angle))
                ux, uy = v + u * math.cos(twa), u * abs(math.sin(twa))
                aws = math.hypot(ux, uy)
                x = 0.0 if aws > 25.0 else 0.6125 * 1000.0 * aws * (1.5 * uy - 0.3 * ux) / 1000.0
                cells.append((min(x, cap), float(value), u10, angle))
    cells.sort(key=lambda c: (-c[0], c[2], c[3]))
    cum, q = 0, 0
    for c in cells:
        q += 1
        cum += round(c[1] * 10000)  # Appendix 2 prints ten-thousandths
        if cum >= 5000:
            break
    used = cells[:q]
    sw, sfw = sum(c[1] for c in used), sum(c[0] * c[1] for c in used)
    swapped = cells[:q - 1] + [cells[q]]
    sw2, sfw2 = sum(c[1] for c in swapped), sum(c[0] * c[1] for c in swapped)
    return {"cap": cap, "q": q, "sw": sw, "sfw": sfw, "result": 0.5144 * 12.0 / 0.7 * sfw / sw,
            "boundary": cells[q - 1], "next": cells[q], "swapped": 0.5144 * 12.0 / 0.7 * sfw2 / sw2}


def builder():
    spec = importlib.util.spec_from_file_location("wind_propulsion_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def assert_hand_values(data):
    # H1: U(z) = U10 (min(z, 300)/10)^(1/9).
    wz = data["wind_at_height_mps"]
    assert wz["10"] == pytest.approx(10.0, **EXACT)
    assert wz["30"] == pytest.approx(10 * 3 ** (1 / 9), **EXACT)
    assert wz["400"] == pytest.approx(10 * 30 ** (1 / 9), **EXACT)
    # H2: u = 6, v = U(30); AWS, AWA.
    t = 10 * 3 ** (1 / 9)
    aws = math.hypot(6.0, t)
    aw = data["apparent_wind"]
    assert aw["aws_mps"] == pytest.approx(aws, **EXACT)
    assert aw["awa_deg"] == pytest.approx(math.degrees(math.atan2(t, 6.0)), **EXACT)
    # H3, H4: q A (CL sin - CD cos), q A (CL cos + CD sin), CFx route.
    q, area, s, c = 0.5 * 1.225 * aws**2, 1000.0, t / aws, 6.0 / aws
    w = data["wing"]
    assert w["lift_n"] == pytest.approx(q * area * 1.5, **EXACT)
    assert w["drag_n"] == pytest.approx(q * area * 0.3, **EXACT)
    assert w["thrust_n"] == pytest.approx(q * area * (1.5 * s - 0.3 * c), **EXACT)
    assert w["side_force_n"] == pytest.approx(q * area * (1.5 * c + 0.3 * s), **EXACT)
    assert w["heel_moment_nm"] == pytest.approx(25 * q * area * (1.5 * c + 0.3 * s), **EXACT)
    assert w["cfx"] == pytest.approx(1.5 * s - 0.3 * c, **EXACT)
    assert w["thrust_from_cfx_n"] == pytest.approx(w["thrust_n"], **EXACT)
    assert w["thrust_per_m2"] == pytest.approx(q * (1.5 * s - 0.3 * c), **EXACT)
    assert data["stowed"]["operating"] is False and data["stowed"]["thrust_n"] == 0.0
    # H5: rotor at spin ratio 2: CL 5, CD 0.7, CP 0.1; AWS 10, AWA 90.
    r = data["rotor"]
    assert (r["cl"], r["cd"], r["area_m2"]) == (pytest.approx(5.0, **EXACT), pytest.approx(0.7, **EXACT), 150.0)
    assert r["thrust_n"] == pytest.approx(45937.5, **EXACT)
    assert r["side_force_n"] == pytest.approx(6431.25, **EXACT)
    assert r["drive_power_w"] == pytest.approx(9187.5, **EXACT)
    # H6: asin(M / (Delta g GM)).
    m = 25 * q * area * (1.5 * c + 0.3 * s)
    assert data["heel_deg"] == pytest.approx(math.degrees(math.asin(m / (2.0e7 * 9.80665 * 1.5))), **EXACT)
    # H7: sail-only speed; residual of the closed-form thrust against the
    # hand-interpolated resistance R = 40 + 60 (V - 2) kN between 2 and 4 m/s.
    se = data["speed_estimate"]
    v = se["speed_mps"]
    assert 3.0 < v < 4.0 and se["converged"] is True
    aws_v = math.hypot(v, t)
    x_v = 0.6125 * aws_v**2 * 1000.0 * (1.5 * t - 0.3 * v) / aws_v / 1000.0
    r_v = 40.0 + 60.0 * (v - 2.0)
    assert se["sail_thrust_kn"] == pytest.approx(x_v, **EXACT)
    assert se["resistance_kn"] == pytest.approx(r_v, **EXACT)
    assert abs(x_v - r_v) < 60.0 * 1e-6
    # H8: route saving at 6 m/s, eta_D 0.7.
    rs = data["route_saving"]
    x_beam = q * area * (1.5 * s - 0.3 * c) / 1000.0
    u_head = 6.0 + t
    d_head = 0.6125 * u_head**2 * 1000.0 * 0.3 / 1000.0
    assert rs["required_shaft_power_kw"] == pytest.approx(360.0 * 6.0 / 0.7, **EXACT)
    assert rs["bins"][0]["thrust_kn"] == pytest.approx(x_beam, **EXACT)
    assert rs["bins"][1]["thrust_kn"] == pytest.approx(-d_head, **EXACT)
    assert rs["bins"][1]["power_saving_kw"] == 0.0
    saving = 0.5 * x_beam * 6.0 / 0.7
    assert rs["expected_power_saving_kw"] == pytest.approx(saving, **EXACT)
    assert rs["saving_fraction"] == pytest.approx(saving / (360.0 * 6.0 / 0.7), **EXACT)
    assert rs["drag_penalty_kw"] == pytest.approx(0.2 * d_head * 6.0 / 0.7, **EXACT)
    assert rs["fuel_saved_t"] == pytest.approx(saving * 1000.0 * 180.0 / 1e6, **EXACT)
    # H9: Circ.896 para 2.3.1 on three cells; q = 2.
    ae = data["available_effective_power"]
    assert ae["q"] == 2 and ae["probability_used"] == pytest.approx(0.6, **EXACT)
    assert ae["feff_peff_kw"] == pytest.approx(
        (0.5144 * 12.0 / 0.7 * (100.0 * 0.3 + 50.0 * 0.3) - 5.0 * 0.3) / 0.6, **EXACT)
    assert data["circ896_matrix"]["cells"] == 26 * 72
    # H10: the Appendix 2 matrix run, recomputed from the CSV in closed form.
    mx, hm = data["circ896_matrix"], hand_matrix()
    assert mx["q"] == hm["q"] == 1049
    assert mx["probability_used"] == pytest.approx(hm["sw"], **EXACT)
    assert mx["resistance_cap_kn"] == pytest.approx(hm["cap"], **EXACT)
    assert mx["sum_force_probability_kn"] == pytest.approx(hm["sfw"], **EXACT)
    assert mx["feff_peff_kw"] == pytest.approx(hm["result"], **EXACT)
    for side, cell in (("boundary_cell", hm["boundary"]), ("next_cell", hm["next"])):
        assert mx[side]["force_kn"] == pytest.approx(cell[0], **EXACT)
        assert (mx[side]["probability"], mx[side]["tws10_mps"], mx[side]["twa_deg"]) == cell[1:]
    # F6: the 135 and 225 deg mirror cells tie at the q boundary.
    assert mx["boundary_cell"]["force_kn"] == mx["next_cell"]["force_kn"]
    assert hm["boundary"][2:] == (5.5, 135.0) and hm["next"][2:] == (5.5, 225.0)
    assert mx["reversed_feff_peff_kw"] == pytest.approx(hm["result"], **EXACT)
    assert mx["tie_swapped_probability"] == pytest.approx(0.4997 + 0.0015, **EXACT)
    assert mx["tie_swapped_feff_peff_kw"] == pytest.approx(hm["swapped"], **EXACT)
    # H11: 135 degrees ranks before 225 at 10 kN irrespective of input order.
    tie = data["tie"]
    assert (tie["q"], tie["probability_used"]) == (2, 0.5)
    assert tie["feff_peff_kw"] == pytest.approx((0.5144 * 10 / 0.8 * 8 - 1) / 0.5, **EXACT)
    # F1 and F5.
    assert data["f5_refused"] == ["WindBin tws10 = nan", "HullResistance resistance = nan",
                                  "available_effective_power eta_d = 0"]
    assert data["f1_refused"] == ["sail_forces aws = nan", "sail_forces rho = inf",
                                  "heel_angle_deg displacement = nan", "Rig area = nan"]


def test_public_functions_match_hand_values(tmp_path):
    assert_hand_values(builder().calculate(tmp_path / "calc"))


def test_delivered_results_match_hand_values():
    assert_hand_values(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_builder_refuses_an_incorrect_tie_order(tmp_path, monkeypatch):
    from digitalmodel.wind_propulsion.performance import ForceCell

    monkeypatch.setattr(ForceCell, "_order_key", lambda c: (-c.force_kn, -c.twa_deg))
    with pytest.raises(ValueError, match="Appendix 2 boundary"):
        builder().build(tmp_path / "scratch", tmp_path / "out")
    assert not (tmp_path / "out/index.html").exists()


def test_regenerated_wrong_value_fails_hand_checks(tmp_path, monkeypatch):
    module = builder()
    original = module.calculate

    def wrong(scratch):
        data = copy.deepcopy(original(scratch))
        data["wing"]["thrust_n"] *= 1.01
        return data

    monkeypatch.setattr(module, "calculate", wrong)
    module.build(tmp_path / "scratch", tmp_path / "out")
    with pytest.raises(AssertionError):
        assert_hand_values(json.loads((tmp_path / "out/results.json").read_text(encoding="utf-8")))


def test_scratch_inside_checkout_is_refused():
    with pytest.raises(ValueError, match="outside the checkout"):
        builder().calculate(ROOT / "scratch-in-checkout")


def test_delivery_rebuilds_byte_identical_with_valid_links(tmp_path):
    module = builder()
    module.kit.check_delivery(module.SPEC, module.build, tmp_path)


def test_rendered_hand_figures_match_the_closed_forms():
    t = 10 * 3 ** (1 / 9)
    aws = math.hypot(6.0, t)
    q = 0.6125 * aws**2
    steps = (REPORT / "index.html").read_text(encoding="utf-8").split('<h2 id="s5">', 1)[1].split('<h2 id="s6">', 1)[0]
    assert f"U(30) = {t:.6f} m/s" in steps
    assert f"U = {10 * 30 ** (1 / 9):.6f} m/s" in steps
    assert f"AWA = atan2({t:.6f}, 6) = {math.degrees(math.atan2(t, 6.0)):.6f}°" in steps
    assert f"= {q:.3f} Pa" in steps
    hm = hand_matrix()
    assert f"R(6.1728) = 360 + 140 × 0.1728 = {hm['cap']:.3f} kN" in steps
    assert f"= {hm['result']:.3f} kW" in steps
    assert "[H11]" in steps and "= 100.880 kW" in steps
    assert "(computed, not hand-checked)" not in (REPORT / "index.html").read_text(encoding="utf-8")


def test_sources_match_the_reviewed_revision_except_documented_corrections():
    # The manifest binds the corrected bytes. The reviewed main commit holds
    # revisions A to E. F6 changes the package and performance tests; main
    # #8840 changes the matrix re-read script and its test. Revision G
    # changes only the module docstring in aero.py. Revision I adds the
    # side_sign input check to aero.py and its F4 tests.
    import hashlib
    import subprocess

    module = builder()
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    revision = manifest["reviewed_source_revision"]
    assert revision == module.SPEC.reviewed_revision
    if subprocess.run(["git", "-C", str(ROOT), "cat-file", "-e", f"{revision}^{{commit}}"],
                      capture_output=True).returncode:
        if subprocess.check_output(["git", "-C", str(ROOT), "rev-parse", "--is-shallow-repository"]).strip() == b"true":
            pytest.skip(f"{revision} is not in this shallow checkout")
        pytest.fail(f"Missing reviewed commit {revision}")
    corrected = {"src/digitalmodel/wind_propulsion/performance.py",
                 "tests/naval_architecture/test_wind_propulsion_performance_inputs_7994.py",
                 "src/digitalmodel/wind_propulsion/sources.py",
                 # main #8840 tightened the Appendix 2 re-read checks after revision E
                 "scripts/wind_propulsion/reread_circ896_matrix.py",
                 "tests/naval_architecture/test_wind_propulsion_matrix_reread_7994.py",
                 # revision I: side_sign rejects nonfinite and non-numeric angles
                 "src/digitalmodel/wind_propulsion/aero.py",
                 "tests/naval_architecture/test_wind_propulsion_side_sign_7994.py"}
    changed = set()
    for path in module.SPEC.sources:
        shown = subprocess.run(["git", "-C", str(ROOT), "show", f"{revision}:{path}"], capture_output=True)
        if path.endswith("/aero.py"):
            if shown.stdout.split(b'"""', 2)[2] != (ROOT / path).read_bytes().split(b'"""', 2)[2]:
                changed.add(path)
        elif shown.returncode or hashlib.sha256(shown.stdout).hexdigest() != manifest["sources"][path]:
            changed.add(path)
    assert changed == corrected


def test_f5_scope_is_specific_to_revision_c():
    scope = "available_effective_power reference speed and efficiency"
    assert scope in (REPORT / "changes.json").read_text(encoding="utf-8")
    summary = (REPORT / "index.html").read_text(encoding="utf-8").split("Fix F5:", 1)[1]
    assert scope in summary.split("</p>", 1)[0].replace("</code>", "")
    fragment = ROOT / "changelog.d/7994-wind-propulsion-performance.md"
    if fragment.exists():  # Consumed at release.
        assert scope in fragment.read_text(encoding="utf-8").replace("`", "")


def test_zero_weight_top_bin_can_change_q(tmp_path, monkeypatch):
    from dataclasses import replace
    from digitalmodel.wind_propulsion import performance

    cells = performance.load_circ896_wind_matrix()
    shifted = [replace(c, tws10_mps=26) if c.tws10_mps == 25.5 else c for c in cells]
    monkeypatch.setattr(performance, "load_circ896_wind_matrix", lambda: shifted)
    result = builder().calculate(tmp_path)["circ896_matrix"]
    assert result["q"] == 1047  # H10 gives 1049 at 25.5 m/s.
    assert result["feff_peff_kw"] == pytest.approx(554.5370132902, **EXACT)
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "changes no matrix result" not in page
    assert "power is unchanged" in page


def test_report_resolves_port_and_quartering_winds():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "AWA = atan2(|v|, u)" in page
    assert "Y = s (L cos AWA + D sin AWA)" in page
    # H3 with the beam wind mirrored, and qA = 61.25 kN at AWS 10 m/s.
    wind = 10 * 3 ** (1 / 9)
    factor = 0.6125 * math.hypot(6, wind)
    assert f"X = {factor * (1.5 * wind - 0.3 * 6):.3f} kN" in page
    assert f"Y = {-factor * (1.5 * 6 + 0.3 * wind):.3f} kN" in page
    assert f"Y = {61.25 * (0.3 - 1.5) / math.sqrt(2):.3f} kN" in page


def test_f4_explains_the_projected_force_sign():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    # Synthetic polar and loads from the F4 test, aft of the beam.
    y = -6125 / 2 + 612.5 * math.sqrt(3) / 2
    assert f"{y:.3f} N at 120°" in page
    assert f"{-y:.3f} N at −120°" in page
    assert "−300°" in page and "below 0 deg" not in page


def test_f4_identifies_the_imo_bearings():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "2.5.2.1" in page and "90° starboard" in page and "270° port" in page
    assert "no side convention" not in page


def test_f3_is_settled_at_the_ittc_source():
    html = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "F3 (settled at the source, revision H)" in html
    assert "Annex E, E.2, Eq. (E-8) (page 38 of 77)" in html
    assert "F3 remains open" not in (REPORT / "README.md").read_text(encoding="utf-8")
