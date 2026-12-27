"""Environmental loads as pressure: published examples, hand checks and page upkeep."""
import math
import warnings
from pathlib import Path

import pytest

from digitalmodel.wind import pressure_chain as pc
from digitalmodel.wind import pressure_figures as pf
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
        # The page states agreement within 0.3 % (Table 13); hold the test to that.
        assert force / 1000 == pytest.approx(printed_kN, rel=0.003)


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
    # UFC Eq. 4-3 with sin(5 theta): integer-degree peak at 77 and 103 deg over the 60 deg end of the beam sector.
    assert wind["Direction, beam sector"] == pytest.approx(1.003410 / 0.957186, abs=2e-6)
    current = {r["step"]: r["ratio"] for r in pc.current_spread()}
    assert current["Water density"] == pytest.approx(1026 / 999)
    assert current["Area: laden or ballast draft"] == pytest.approx(12 / 7)
    assert all(r["ratio"] >= 1 for r in pc.wind_spread() + pc.current_spread())


def test_code_records_need_clause_for_every_statement(tmp_path):
    data = pr.load_codes()
    assert {r["code"] for r in data["codes"]} >= {"OCIMF MEG4", "PIANC WG 153B", "BS 6349-1", "UFC 4-159-03",
                                                   "API RP 2SK", "DNV-RP-C205 / DNV-OS-E301", "ISO 19901-1",
                                                   "API RP 2A-WSD"}
    bad = pr.CODES_PATH.read_text(encoding="utf-8").replace('clause: "Appendix A2, p235"', 'clause: ""')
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


# ---------------------------------------------------------------- independent checks (review of #5706)
# The arithmetic below does not use the module's inputs: speeds, densities and ratios are typed in
# from their sources, so a change to the register or the chain shows up here as a failure.

KNOT_M_S = 0.514444
V30 = 60 * KNOT_M_S


def _froya_10m(u0, t):
    """DNV-RP-C205 2.3.2.12 at 10 m: U(T) = U0 [1 + 0.41 x 0.06 (1 + 0.043 U0) ln(3600 / T)]."""
    return u0 * (1 + 0.41 * 0.06 * (1 + 0.043 * u0) * math.log(3600 / t))


def _hour_from_30s():
    """Positive root of the 10 m Froya expression for the hourly mean behind 60 kn at 30 s."""
    k = 0.41 * 0.06 * math.log(3600 / 30)
    a, b = k * 0.043, 1 + k
    return (-b + math.sqrt(b * b + 4 * a * V30)) / (2 * a)


def _norm(text):
    return " ".join(text.split())


def test_headline_wind_ratios_independently():
    u = _hour_from_30s()
    assert u == pytest.approx(24.8227863, abs=1e-6)
    bs = 0.85 * _froya_10m(u, 3.0)              # BS 6349-1 one minute = 0.85 of the 3 s gust
    hurricane = u / 0.706                       # UFC 2016 Change 2 Figure 3-5, V3600/V30 hurricane
    steady, hourly = (hurricane / bs) ** 2, (hurricane / u) ** 2
    assert steady == pytest.approx(1.500037, abs=2e-6)
    assert hourly == pytest.approx(2.006276, abs=2e-6)
    rows = {r["step"]: r for r in pc.wind_spread()}
    r1 = rows["Averaging period and gust ratio (steady codes)"]
    assert r1["ratio"] == pytest.approx(steady, rel=1e-6)
    assert "BS 6349-1" in r1["between"] and "2016 C2" in r1["between"] and "hurricane" in r1["between"]
    r2 = rows["Averaging, hourly mean to the largest steady"]
    assert r2["ratio"] == pytest.approx(hourly, rel=1e-6)
    assert "1 h mean" in r2["between"] and "2016 C2 hurricane" in r2["between"]


def test_headline_current_ratio_independently():
    chi = 230 * 0.98 / (32.2 * 0.80)            # LwL^2 Cm B T / (B Cb LwL B T)
    c0 = 0.22 * math.sqrt(chi)
    cyc = c0 + (3.2 - c0) * (12 / 15) ** 2
    assert cyc / c0 == pytest.approx(3.507047, abs=2e-6)
    row = next(r for r in pc.current_spread() if r["step"].startswith("Coefficient: underkeel"))
    assert row["ratio"] == pytest.approx(cyc / c0, rel=1e-6)
    assert "T/d 0.80" in row["between"]


def test_headline_equal_pressure_speeds_independently():
    v_common = V30 * math.sqrt(1.225 / 1026.0)
    v_meg4 = V30 * math.sqrt(1.28 / 1026.0)
    assert v_common == pytest.approx(1.066556, abs=2e-6)
    assert v_meg4 == pytest.approx(1.090236, abs=2e-6)
    speeds = pr.equal_pressure_speeds()
    assert speeds["1.225 kg/m3 air"] == pytest.approx(v_common, rel=1e-6)
    assert speeds["MEG4 1.28 kg/m3 air"] == pytest.approx(v_meg4, rel=1e-6)
    _, equal = pc.chain_summary()
    assert equal == pytest.approx(v_common, rel=1e-6)


def test_headline_numbers_are_bound_to_their_labels_on_the_page():
    head = _norm((DOCS / "loads-as-pressure.md").read_text(encoding="utf-8").split("## The chain")[0])
    for phrase in (
        "factor of 1.50 (BS 6349-1 one-minute to UFC 2016 Change 2 Figure 3-5 hurricane 30 s)",
        "by 2.01 against the hourly mean",
        "Both factors vary the speed alone, gust conversion included",
        "excludes the fluctuating load",
        "mixed-edition sensitivity",
        "grows by a factor of 3.51 from deep water to a keel at 80 % of the water depth, with K = 2",
        "the exponent K moves it by 1.54, a sensitivity and not a further factor on 3.51",
        "584 Pa at 1.225 kg/m3. A current of 1.07 m/s (2.07 kn)",
        "610 Pa, matched by 1.09 m/s",
        "direction over the 60 to 120 deg beam sector 1.05",
    ):
        assert phrase in head, phrase


def test_density_choices_name_their_source():
    rows = {r["code"]: r for r in pc.wind_pressure_rows()}
    expected = {"OCIMF MEG4": (1.28, "MEG4"), "UFC 2016 C2 ratio, non hurricane": (1.221, "UFC 2020"),
                "UFC 2016 C2 ratio, hurricane": (1.221, "UFC 2020"), "DNV-RP-C205, 1 min": (1.226, "DNV-RP-C205"),
                "PIANC WG 153B, 30 s": (1.225, "assumed"), "PIANC WG 153B, 60 s": (1.225, "assumed"),
                "BS 6349-1": (1.225, "assumed"), "API RP 2SK Method 1": (1.225, "assumed"),
                "1 h mean: 2SK M2, OS-E301, ISO": (1.226, "assumed for 2SK and ISO")}
    assert set(rows) == set(expected)
    for code, (rho, source) in expected.items():
        assert rows[code]["rho"] == rho and source in rows[code]["rho_source"], code
        assert rows[code]["rho_source"] != "code"


#: Figure 3 density basis by row, as the review of #5732 round 2 lists it.
FIGURE3_BASIS = {"OCIMF MEG4": "code", "UFC 2016 C2 ratio, non hurricane": "code",
                 "UFC 2016 C2 ratio, hurricane": "code", "DNV-RP-C205, 1 min": "code",
                 "PIANC WG 153B, 30 s": "fallback", "PIANC WG 153B, 60 s": "fallback",
                 "BS 6349-1": "fallback", "API RP 2SK Method 1": "fallback",
                 "1 h mean: 2SK M2, OS-E301, ISO": "borrowed"}


def test_density_fallback_flag_is_explicit_by_row():
    rows = {r["code"]: r for r in pc.wind_pressure_rows()}
    assert {c: r["rho_basis"] for c, r in rows.items()} == FIGURE3_BASIS
    for code, r in rows.items():
        assert r["rho_fallback"] is (FIGURE3_BASIS[code] == "fallback"), code
        if r["rho_fallback"]:
            assert r["rho"] == pc.COMMON_AIR, code
    assert rows["1 h mean: 2SK M2, OS-E301, ISO"]["rho"] == 1.226


def test_figure3_markers_and_legend_by_row():
    import re
    rows = pc.wind_pressure_rows()
    svg = pf.pressure_bars(rows)
    labels = re.findall(r">(\d+\.\d)( \*| \u2020)?</text>", svg)
    assert len(labels) == len(rows)
    marks = {"code": "", "fallback": " *", "borrowed": " \u2020"}
    for r, (value, mark) in zip(rows, labels):
        assert value == f'{r["q10_Pa"]:.1f}', r["code"]
        assert mark == marks[r["rho_basis"]], r["code"]
    # MEG4 keeps its own 1.28 kg/m3 at 609.8 Pa, unmarked; 1.225 would give 583.6 Pa.
    meg4 = next(r for r in rows if r["code"] == "OCIMF MEG4")
    assert (meg4["rho"], round(meg4["q10_Pa"], 1), round(meg4["q10_common_Pa"], 1)) == (1.28, 609.8, 583.6)
    assert "* 1.225 kg/m3 assumed by this comparison" in svg
    assert "\u2020 1.226 kg/m3 from DNV-RP-C205 5.2.1, taken for OS-E301; assumed for API RP 2SK M2 and ISO 19901-1" in svg
    # The density is sourced from RP-C205; no separate OS-E301 density clause was read.
    assert "the OS-E301 value" not in svg
    hourly = next(r for r in rows if r["rho_basis"] == "borrowed")
    assert hourly["rho_source"].startswith("DNV-RP-C205 1.226")
    # Each legend line appears only when a row uses it.
    code_only = [r for r in rows if r["rho_basis"] == "code"]
    plain = pf.pressure_bars(code_only)
    assert "assumed by this comparison" not in plain and "\u2020" not in plain and " *<" not in plain


def test_ufc_gust_ratios_are_the_2016_change_2_reading():
    reg = load_register()
    entry = reg["mooring.ufc.ratios"]
    ratios = entry.require()
    assert ratios == {"hour_over_30_non_hurricane": 0.753, "hour_over_30_hurricane": 0.706,
                      "three_over_30_non_hurricane": 1.145, "three_over_30_hurricane": 1.175,
                      "sixty_over_30_non_hurricane": 0.938, "sixty_over_30_hurricane": 0.932,
                      "four_hundred_over_30_hurricane": 0.780}
    assert "2016 Change 2" in entry.source.edition and "p39" in entry.source.locator
    rows = {r["code"]: r for r in pc.wind_pressure_rows()}
    assert rows["UFC 2016 C2 ratio, hurricane"]["U10_m_s"] == pytest.approx(_hour_from_30s() / 0.706, rel=1e-6)
    assert rows["UFC 2016 C2 ratio, non hurricane"]["U10_m_s"] == pytest.approx(_hour_from_30s() / 0.753, rel=1e-6)
    assert all("2016 Change 2 Figure 3-5, p39" in r["clause"] for r in rows.values() if r["code"].startswith("UFC"))


def test_full_force_checks_independently():
    # Ship at berth, 1 m/s beam current, laden: 0.5 x 1026 x 1^2 x 230 x 12 x Cyc.
    c0 = 0.22 * math.sqrt(230 * 0.98 / (32.2 * 0.80))
    cyc = c0 + (3.2 - c0) * 0.8 ** 2
    current = 0.5 * 1026.0 * 230 * 12 * cyc / 1000
    assert current == pytest.approx(3231.43, abs=0.01)
    laden = next(r for r in pc.current_rows() if r["case"].startswith("UFC Eq. 4-9, laden"))
    assert laden["F_kN"] == pytest.approx(current, rel=1e-6)
    # MEG4 wind on the ship with UFC Eq. 4-2: q x height part x 0.92 x 2900 m2.
    height = (2300 * 0.5 ** (2 / 7) + 600 * 2 ** (2 / 7)) / 2900
    wind = 0.5 * 1.28 * V30 ** 2 * height * 0.92 * 2900 / 1000
    assert wind == pytest.approx(1468.74, abs=0.01)
    cell = next(c for c in pc.wind_force_matrix(pc.Ship()) if c["basis"] == "OCIMF MEG4" and c["model"] == "UFC Eq. 4-2")
    assert cell["F_kN"] == pytest.approx(wind, rel=1e-5)


def test_off_beam_current_scales_with_sin_theta():
    beam = pc.ufc_transverse_current(1026.0, 1.0, 230.0, 12.0, 2.0)
    assert beam == pytest.approx(0.5 * 1026.0 * 230 * 12 * 2.0)
    assert pc.ufc_transverse_current(1026.0, 1.0, 230.0, 12.0, 2.0, 60.0) == pytest.approx(beam * math.sqrt(3) / 2)
    assert pc.ufc_transverse_current(1026.0, 1.0, 230.0, 12.0, 2.0, 30.0) == pytest.approx(beam * 0.5)


def test_current_rows_flag_speeds_outside_the_ufc_range():
    with warnings.catch_warnings():
        warnings.simplefilter("error")                      # 1.0 m/s: no warning
        rows = pc.current_rows()
    assert all("within UFC moderate range for wide channels" in r["check"] for r in rows if r["system"] != "Dolphin")
    # 1.5 m/s is inside the UFC moderate range (p72-73), and consultation is advised from 1.5 m/s.
    with pytest.warns(UserWarning, match="at the top of the UFC Eq. 4-9 moderate range for wide channels"):
        rows = pc.current_rows(speed=1.5)
    assert all("at the UFC 1.5 m/s limit for wide channels; consultation advised" in r["check"]
               for r in rows if r["system"] != "Dolphin")
    just_above = math.nextafter(1.5, 2.0)
    with pytest.warns(UserWarning, match="above the UFC Eq. 4-9 moderate range .*restricted channels"):
        rows = pc.current_rows(speed=just_above)
    assert all("OUTSIDE UFC moderate range for wide channels" in r["check"] for r in rows if r["system"] != "Dolphin")
    with pytest.warns(UserWarning, match="above the UFC Eq. 4-9"):
        rows = pc.current_rows(speed=2.0)
    assert all("OUTSIDE UFC moderate range" in r["check"] for r in rows if r["system"] != "Dolphin")


def test_current_rows_refuse_a_negative_speed():
    # -2 and +2 m/s give the same squared load; a sign must not pass the range check.
    for bad in (-2.0, -1e-9, float("nan")):
        with pytest.raises(ValueError, match="magnitude"):
            pc.current_rows(speed=bad)
    assert pc.current_rows(speed=0.0)[0]["F_kN"] == 0.0


def test_dolphin_current_limits_and_kappa_sensitivity():
    rows = {r["case"]: r for r in pc.current_rows() if r["system"] == "Dolphin"}
    cd_corroded = (29 + 4 * math.log10(3e-3 / 1.8)) / 20      # DNV 6.7.1.5 with k = 3 mm, D = 1.8 m
    base = 0.5 * 1026.0 * (7 / 9) * 1.8 * 12 / 1000          # q x full-depth 1/7 profile x area
    full = rows["DNV cylinder, highly corroded"]
    assert full["C"] == pytest.approx(cd_corroded, rel=1e-6) and full["rho"] == 1026.0
    assert full["F_kN"] == pytest.approx(base * cd_corroded, rel=1e-6)
    assert full["F_kN"] == pytest.approx(7.71, abs=0.005)
    kappa = 0.82 + (0.90 - 0.82) * (2 * 12 / 1.8 - 10) / 10  # Table 6-2 row B between l/d 10 and 20
    assert kappa == pytest.approx(0.847, abs=5e-4)
    sens = next(r for c, r in rows.items() if c.startswith("DNV highly corroded, seabed end only"))
    assert sens["F_kN"] == pytest.approx(base * cd_corroded * kappa, rel=1e-6)
    assert sens["F_kN"] == pytest.approx(6.53, abs=0.005)
    assert not any("rough" in c or "marine growth" in c for c in rows)


def _locator(text):
    return text.replace(",", "").replace(" ", "")


def test_meg4_densities_in_tables_agree_with_the_register():
    """Tables 1 to 3 draw MEG4 densities from pressure_chain_codes.yml; each must match its register entry."""
    reg = load_register()
    meg4 = next(r for r in pr.load_codes()["codes"] if r["code"] == "OCIMF MEG4")
    air = reg["mooring.meg4.density"]
    assert meg4["air"]["text"] == f"{air.require():g} kg/m3"
    assert _locator(meg4["air"]["clause"]) == _locator(air.source.locator)
    # The salt-water value read in a held copy is not yet independently checked: no register entry, so
    # Table 2 reads not established and the record has 4 of 8 fields until one is added.
    if "mooring.meg4.water_density" in reg:
        water = reg["mooring.meg4.water_density"]
        assert meg4["water"]["text"].startswith(f"{water.require():g} kg/m3")
        assert _locator(meg4["water"]["clause"]) == _locator(water.source.locator)
    else:
        assert meg4["water"] == {"text": "not established", "clause": ""}
    page = (DOCS / "loads-as-pressure.md").read_text(encoding="utf-8")
    assert "| OCIMF MEG4 | not established | not established | not established |" in page
    assert "| OCIMF MEG4 | 4th edition, 2018 | from the mooring method records or confirmed register entries | 4 of 8 |" in page


def test_fallback_density_is_qualified_per_code():
    """#5732 round 3: 1.225 kg/m3 is this comparison's choice, not a claim that each code gives none.

    BS 6349-1 (2000) 42.2 (p92) gives a temperature-dependent range over 0 to 30 degC; the PIANC and
    API RP 2SK density clauses were not read. The caption, legend and Table 4 say so per code.
    """
    rows = {r["code"]: r for r in pc.wind_pressure_rows()}
    assert "BS 42.2, p92" in rows["BS 6349-1"]["rho_source"]
    assert "0 to 30 degC" in rows["BS 6349-1"]["rho_source"]
    for code in ("PIANC WG 153B, 30 s", "PIANC WG 153B, 60 s", "API RP 2SK Method 1"):
        assert "not read here" in rows[code]["rho_source"], code
    for r in rows.values():
        if r["rho_fallback"]:
            assert "1.225 assumed" in r["rho_source"] and "not established" not in r["rho_source"], r["code"]
    page = (DOCS / "loads-as-pressure.md").read_text(encoding="utf-8")
    caption = page[page.index("Figure 3. Steps 1 to 4"):page.index("- The averaging period sets the speed")]
    caption = " ".join(caption.split())
    assert "An asterisk marks the four rows where this comparison assumes 1.225 kg/m3" in caption
    assert "42.2, p92 of the July 2000 print" in caption
    assert "whose code gives no air density" not in caption
    # Round 4: the caption discloses the unread clauses and does not claim what the codes prescribe.
    assert "The PIANC and API RP 2SK density clauses were not read here." in caption
    assert "prescribe" not in caption and "study's choice" not in caption
