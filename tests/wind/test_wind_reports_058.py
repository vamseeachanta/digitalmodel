"""Checks for sampled wind, storm comparisons and load report figures."""

from xml.etree import ElementTree as ET

import pytest

from digitalmodel.wind import gust_spectra as gs, gust_spectra_figures as gf
from digitalmodel.wind import mooring as m, mooring_figures as mf, mooring_report as mr
from digitalmodel.wind import pressure_chain as pc, pressure_figures as pf, pressure_report as pr
from digitalmodel.wind.coefficients import EN1991Profile
from digitalmodel.wind.crosswind import en1991_crosswind
from digitalmodel.wind.gust import en1991_cscd
from digitalmodel.wind.mooring_animation import animation_data, final_peaks, svg
from digitalmodel.wind.sources import load_register


def test_inclusive_fft_bins():
    # API RP 2SK Appendix B, NPD. Both endpoints are Fourier lines.
    expected = sum(m.npd_spectrum(k / 3600, 25) for k in range(6, 13)) / 3600
    assert expected == pytest.approx(0.959872, abs=1e-6)
    assert gs.band_variance(m.npd_spectrum, 25, 300, 600) == pytest.approx(expected)


def test_hourly_peak_outside_zoom():
    # Six half-second samples starting at 3342.5 s.
    data = animation_data(1)
    assert 'class="wa-peak" data-key="3 s"' not in svg(data)
    assert final_peaks(data)["3 s"] == pytest.approx((211.660289 / 6, 3342.5, 3345.5))


def test_storm_axis():
    curves = {a: lambda f, a=a: gs.api_spectrum(f, 40, alpha=a) for a in gs.bounds()}
    svg = ET.fromstring(gf.spectrum_chart(curves, lambda f: m.npd_spectrum(f, 40), gs.SURGE_PERIODS, 40))
    line = next(p for p in svg.findall("{*}polyline") if p.findtext("{*}title") == "NPD spectrum")
    first_y = float(line.get("points").split()[0].split(",")[1])
    maximum = max(int(t.text) for t in svg.findall("{*}text") if t.text.isdigit())
    assert (390 - first_y) * maximum / 290 == pytest.approx(3744.68, abs=1)


@pytest.mark.parametrize("seconds", [60, 1.5, 0])
def test_complete_mean(seconds):
    with pytest.raises(ValueError):
        gs.largest_mean([20] * 30, seconds, 1)


def test_unknown_spectrum():
    with pytest.raises(ValueError):
        gs.formula_gust("npd", 3, 25)


@pytest.mark.parametrize("speed", [True, 0, -1, float("nan"), float("inf")])
def test_crosswind_speed(speed):
    with pytest.raises(ValueError, match="mean_speed_top"):
        en1991_crosswind(load_register(), 1, height=60, diameter=2, natural_frequency=0.5,
                         mass_per_length=500, log_decrement=0.03, mean_speed_top=speed)


@pytest.mark.parametrize("key", ["basic_speed", "height", "width", "natural_frequency", "log_decrement"])
def test_gust_inputs(key):
    reg = load_register()
    kwargs = dict(basic_speed=25, height=60, width=2, natural_frequency=0.5, log_decrement=0.03)
    profile = EN1991Profile.from_register(reg, "II")
    assert en1991_cscd(reg, profile, **kwargs).value == pytest.approx(1.402653)
    kwargs[key] = 0
    with pytest.raises(ValueError, match=key):
        en1991_cscd(reg, profile, **kwargs)


def test_record_interval():
    records = {key: data["records"] for key, data in gs.side_by_side(25, (0,), 3).items()}
    assert "plotted every 3 s" in gf.record_chart(records, 25, 3)


def test_hurricane_ordinate():
    # UFC 4-159-03 (2016 Change 2) Fig. 3-5, 400 s relative to 3600 s.
    svg = mr.figures(m.comparison(), m.spectrum_study())["mooring-gust-periods"]
    assert f"UFC (2016), hurricane, 400 s: {0.780 / 0.706:.3f}" in svg
    assert not any(mark.get("stroke") == "#CC79A7" for mark in ET.fromstring(svg).findall("{*}polyline"))


@pytest.mark.parametrize("chart", [mf.chart, mf.spread_chart])
def test_force_basis(chart):
    svg = chart(m.comparison(area_m2=2, rho=1.2, cf=1.1))
    assert "1.2 kg/m3, A = 2 m2, Cf = 1.1" in svg


def test_quoted_speed():
    svg = mf.mixup_figure(m.mixup_trace(40 * m.KNOT))
    assert "40 kn = 20.58 m/s" in svg and "259.4 N" in svg
    assert "60 kn" not in svg


def test_instantaneous_gust():
    cases = m.mixup_trace()
    assert max(cases[0]["series"][1800:3000]) > 60 * m.KNOT
    assert "instantaneous gusts can exceed" in mf.mixup_figure(cases)


def test_reference_code():
    svg = mf.spread_chart(m.comparison(), "API RP 2SK (2005) Method 1")
    assert "+5.9 %" in svg
    text = [el.text for el in ET.fromstring(svg).findall("{*}text")]
    assert text.count("governing") == 1
    assert text[text.index("API RP 2SK (2005) Method 1") + 2] == "governing"


def test_trace_labels():
    svg = mf.time_trace(*m.averaging_trace(dt=1), dt=1)
    assert "1 s samples" in svg and "each 12 s" in svg and "0.5 s" not in svg


@pytest.mark.parametrize("dt", [True, 0, -1])
def test_trace_dt(dt):
    with pytest.raises(ValueError, match="dt"):
        mf.time_trace(*m.averaging_trace(), dt=dt)


def test_end_of_hour():
    ET.fromstring(mf.time_trace(*m.averaging_trace(), zoom=(3000, 3600)))
    ET.fromstring(mf.mixup_figure(m.mixup_trace(), window=(3000, 3600)))


def period_chart(speeds):
    points = [(3, 1.5), (3600, 1)]
    return mf.period_chart(m._froya(), points, dict(hurricane=points, non_hurricane=points),
                           points, speeds_kn=speeds)


def test_period_legend():
    assert "40, 60, 80 kn" in period_chart((40, 60, 80))
    assert "20, 40, 60, 80, 100 kn" in period_chart((20, 40, 60, 80, 100))


@pytest.mark.parametrize("bad", [0, True])
def test_period_speed(bad):
    with pytest.raises(ValueError):
        period_chart((bad,))


def test_ballast_centroid():
    # UFC 2020 Eq. 4-2. Both ends of the superstructure rise by 5 m.
    ship = pc.Ship(superstructure_area=1800)
    cell = pc.wind_force_matrix(ship, True)[0]
    expected = 0.64 * (60 * m.KNOT)**2 * 0.92 * (3450 * 0.75**(2/7) + 1800 * 2.5**(2/7))
    assert cell["F_kN"] == pytest.approx(expected / 1000)
    assert pc.ship_parts(ship, True)[1] == (1800, 25)


def test_height_iterator():
    assert pc.froya_height_factor(iter([(100, 10)]), 30, 30) == pytest.approx(1)
    for parts in ([], [(0, 10)], [(-1, 10), (2, 10)]):
        with pytest.raises(ValueError):
            pc.froya_height_factor(parts, 30, 30)


def test_low_freeboard():
    assert pc.wind_force_matrix(pc.Barge(draft=5))[1]["F_kN"] == pytest.approx(30.360, abs=0.001)


@pytest.mark.parametrize("system", [pc.Barge(draft=7), pc.Dolphin(diameter=-1.8),
                                    pc.Ship(hull_area=-1), pc.Ship(beam=0)])
def test_wind_geometry(system):
    with pytest.raises(ValueError):
        pc.wind_force_matrix(system)


@pytest.mark.parametrize("kwargs", [dict(speed=True), dict(speed=False), dict(speed=float("inf")),
                                    dict(ship=pc.Ship(midship_coefficient=0)),
                                    dict(ship=pc.Ship(block_coefficient=1.1)), dict(barge=pc.Barge(beam=-1))])
def test_current_inputs(kwargs):
    with pytest.raises(ValueError):
        pc.current_rows(**kwargs)


def test_total_force():
    table = mr.spread_table(m.comparison(area_m2=2900))
    assert "Force (N)" in table and "1692321.2" in table


def test_ballast_matrix():
    cells = pc.wind_force_matrix(pc.Ship(), True)
    svg = pf.matrix_chart(cells, list(dict.fromkeys(c["model"] for c in cells)))
    assert "Ballast ship, 4050 m2" in svg


def test_current_profile_caption():
    assert pc.profile_mean_square(1/7, 12, 0, 12) == pytest.approx(7/9)
    assert "current profile" in pf.chain_chart()


def test_study_speed():
    study = gs.side_by_side(15)
    assert "1.560" in pr.gust_maxima_table(study)
    assert "1.23" in pr.gust_surge_table(study) and "1.23" in pr.gust_why(study)


def test_spectral_explanation():
    # API RP 2SK Eq. B.14 at half fp.
    assert gs.api_spectrum(0.03125, 25) / gs.api_spectrum(0, 25) == pytest.approx(1.75**(-5/3))
    assert "approaches" in pr.gust_why(gs.side_by_side())
    assert "NPD gives the larger 3 s" in pr.gust_why(gs.side_by_side(40))
