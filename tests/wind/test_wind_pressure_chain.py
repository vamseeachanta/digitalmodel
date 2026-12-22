"""Environmental loads as pressure: published examples, hand checks and page upkeep."""
from pathlib import Path

import pytest

from digitalmodel.wind import pressure_chain as pc
from digitalmodel.wind import pressure_report as pr
from digitalmodel.wind.benchmark_report import render
from digitalmodel.wind.sources import load_register

DOCS = Path("docs/domains/wind")


def test_ufc_current_reproduces_table_4_6():
    """UFC 4-159-03 (2020) Figure 4-11 (p74) and Table 4-6 (p73), FFG-7 at 1.5 m/s."""
    f = pr.FFG7
    chi = pc.ufc_chi(f["waterline_length"], f["beam"], f["draft"], f["volume"], f["midship_coefficient"])
    assert chi == pytest.approx(14.89, abs=0.005)
    assert pc.ufc_cyc(chi, 0.0) == pytest.approx(0.8489, abs=5e-5)
    rho = load_register()["current.ufc.water_density"].require()["salt"]
    for td, _, printed_kN in f["rows"]:
        force = pc.ufc_transverse_current(rho, f["speed"], f["waterline_length"], f["draft"], pc.ufc_cyc(chi, td))
        assert force / 1000 == pytest.approx(printed_kN, rel=0.005)


def test_ufc_cyc_limits_and_exponent():
    chi = 9.0
    c0 = 0.22 * 3.0
    assert pc.ufc_cyc(chi, 0.0) == pytest.approx(c0)
    assert pc.ufc_cyc(chi, 1.0) == pytest.approx(3.2)
    assert pc.ufc_cyc(chi, 0.5, 2) == pytest.approx(c0 + (3.2 - c0) * 0.25)
    assert pc.ufc_cyc(chi, 0.5, 5) < pc.ufc_cyc(chi, 0.5, 3) < pc.ufc_cyc(chi, 0.5, 2)
    with pytest.raises(ValueError):
        pc.ufc_cyc(chi, 1.2)


def test_ufc_wind_shape_and_destroyer_example():
    """Figure 4-4 (p59) and the destroyer Cyw of p59-60."""
    for theta, printed in pr.FIG_4_4:
        assert pc.ufc_wind_shape(theta) == pytest.approx(printed, abs=6e-4)
    d = pr.DESTROYER
    hull = d["total_area"] - d["superstructure_area"]
    h = pc.ufc_height_factor(hull, d["superstructure_area"], hull / d["hull_height"], d["superstructure_height"])
    assert h == pytest.approx(d["printed"], abs=5e-4)


def test_ufc_height_part_times_c_is_the_benchmark_drag():
    from digitalmodel.wind import coefficients as co

    reg, ship = load_register(), pc.Ship()
    c = reg["ship.ufc.c"].require()["typical"]
    full = co.ufc_transverse_drag(reg, c, ship.hull_area, ship.superstructure_area, ship.waterline_length,
                                  ship.superstructure_height)
    part = pc.ufc_height_factor(ship.hull_area, ship.superstructure_area, ship.waterline_length,
                                ship.superstructure_height)
    assert full == pytest.approx(c * part)


def test_pressure_and_equal_pressure_speed():
    assert pc.pressure(1.225, 60 * pc.KNOT) == pytest.approx(583.559, abs=1e-3)
    v = pc.equal_pressure_speed(60 * pc.KNOT, 1.225, 1026.0)
    assert pc.pressure(1026.0, v) == pytest.approx(pc.pressure(1.225, 60 * pc.KNOT))
    with pytest.raises(ValueError):
        pc.pressure(0.0, 1.0)


def test_profile_mean_square_by_hand():
    # Uniform profile: factor 1. Full depth, exponent a: 1 / (2a + 1).
    assert pc.profile_mean_square(0.0, 10, 0, 4) == pytest.approx(1.0)
    assert pc.profile_mean_square(1 / 7, 12, 0, 12) == pytest.approx(7 / 9)
    # Midpoint rule over the top 8 m of 10 m.
    n, d, t, a = 20000, 10.0, 8.0, 1 / 7
    numeric = sum(((d - (k + 0.5) * t / n) / d) ** (2 * a) for k in range(n)) / n
    assert pc.profile_mean_square(a, d, 0, t) == pytest.approx(numeric, rel=1e-6)
    with pytest.raises(ValueError):
        pc.profile_mean_square(a, 10, 0, 11)


def test_force_matrix_is_the_product_of_its_steps():
    for system in (pc.Ship(), pc.Barge(), pc.Dolphin()):
        for c in pc.wind_force_matrix(system):
            assert c["F_kN"] * 1000 == pytest.approx(c["q10_Pa"] * c["height"] * c["C"] * c["A_m2"])
    rows = {r["code"]: r for r in pc.wind_pressure_rows()}
    assert rows["OCIMF MEG4"]["rho"] == 1.28
    assert rows["PIANC WG 153B, 30 s"]["q10_Pa"] == pytest.approx(583.559, abs=1e-3)


def test_froya_height_factor_is_one_at_10_m():
    assert pc.froya_height_factor([(1.0, 10.0)], 30.0, 30.0) == pytest.approx(1.0)
    assert pc.froya_height_factor([(1.0, 5.0)], 30.0, 30.0) < 1.0 < pc.froya_height_factor([(1.0, 20.0)], 30.0, 30.0)


def test_spread_ratios_by_hand():
    reg = load_register()
    wind = {r["step"]: r["ratio"] for r in pc.wind_spread()}
    assert wind["Air density"] == pytest.approx(1.28 / reg["loads.api.air_density"].require())
    ship = pc.Ship()
    assert wind["Area: laden or ballast windage"] == pytest.approx(
        (ship.hull_area + 5 * ship.waterline_length + ship.superstructure_area) / (ship.hull_area + ship.superstructure_area))
    assert wind["Coefficient model"] == pytest.approx(1.2 / 0.92)
    current = {r["step"]: r["ratio"] for r in pc.current_spread()}
    assert current["Water density"] == pytest.approx(1026 / 999)
    assert current["Area: laden or ballast draft"] == pytest.approx(12 / 7)
    assert all(r["ratio"] >= 1 for r in pc.wind_spread() + pc.current_spread())


def test_code_records_need_clause_for_every_statement(tmp_path):
    data = pr.load_codes()
    assert {r["code"] for r in data["codes"]} >= {"OCIMF MEG4", "PIANC WG 153B", "BS 6349-1", "UFC 4-159-03",
                                                   "API RP 2SK", "DNV-RP-C205 / DNV-OS-E301", "ISO 19901-1"}
    bad = pr.CODES_PATH.read_text(encoding="utf-8").replace('clause: "Appendix A, p234"', 'clause: ""')
    path = tmp_path / "codes.yml"
    path.write_text(bad, encoding="utf-8")
    with pytest.raises(ValueError, match="clause and page"):
        pr.load_codes(path)


def test_page_figures_and_html_are_current():
    page = (DOCS / "loads-as-pressure.md").read_text(encoding="utf-8")
    assert render(page, pr.generated_parts()) == page
    for name, svg in pr.figures().items():
        assert (DOCS / "figures" / f"{name}.svg").read_text(encoding="utf-8") == svg
    assert (DOCS / "loads-as-pressure.html").read_text(encoding="utf-8") == pr.html_page(page)


def test_page_prose_numbers_match_the_study():
    page = (DOCS / "loads-as-pressure.md").read_text(encoding="utf-8")
    wind = {r["step"]: r["ratio"] for r in pc.wind_spread()}
    current = {r["step"]: r["ratio"] for r in pc.current_spread()}
    for value in (wind["Averaging period and gust ratio (steady codes)"], wind["Averaging, hourly mean to the largest steady"],
                  wind["Area: laden or ballast windage"], wind["Coefficient model"],
                  current["Coefficient: underkeel clearance (deep water to T/d)"], current["Coefficient: exponent K"],
                  current["Area: laden or ballast draft"]):
        assert f"{value:.2f}" in page.split("## The chain")[0]
    _, equal = pc.chain_summary()
    assert f"{equal:.2f} m/s" in page and f"{equal / pc.KNOT:.2f} kn" in page
    cells = pc.wind_force_matrix(pc.Ship())
    steady = [c["F_kN"] for c in cells if not c["basis"].startswith("1 h")]
    assert f"{max(steady) / min(steady):.2f} times" in page


def test_dolphin_coefficients_follow_the_register():
    reg = load_register()
    models = pc.wind_models(pc.Dolphin())
    assert models["API RP 2A cylinder"][0] == reg["loads.api.shape"].require()["cylindrical_sections"]
    # Painted pile: smooth CDS. l/d doubled for the end at the water: 2 x 6 / 1.8, between 5 (0.80) and 10 (0.82).
    kappa = 0.80 + 0.02 * (2 * 6 / 1.8 - 5) / 5
    assert models["DNV cylinder"][0] == pytest.approx(reg["cylinder.dnv.cds"].require()["smooth"] * kappa)
