"""Code method records, averaging-period comparisons and the generated HTML edition."""
import math
import re
from html.parser import HTMLParser
from pathlib import Path

import pytest

from digitalmodel.wind import mooring, mooring_report
from digitalmodel.wind.mooring_codes import MISSING, cell, load_methods
from digitalmodel.wind.mooring_html import render_html

DOCS = Path("docs/domains/wind")
KN = 0.514444


def hour_from(speed, seconds):
    """Hand inversion: speed = (1+a) U0 + 0.043 a U0^2, a = -0.41 x 0.06 ln(t/3600)."""
    a = -0.41*0.06*math.log(seconds/3600)
    if a == 0:
        return speed
    return 2*speed/(1+a+math.sqrt((1+a)**2+4*0.043*a*speed))


def short_mean(u0, seconds):
    return u0*(1-0.41*0.06*(1+0.043*u0)*math.log(seconds/3600))


def test_period_mixup_against_hand_inversion():
    seconds = {"3 s": 3, "30 s": 30, "1 min": 60, "10 min": 600, "1 h": 3600}
    rows = mooring.period_mixup()
    assert [r["given"] for r in rows] == list(seconds)
    for row in rows:
        u0 = hour_from(60*KN, seconds[row["given"]])
        assert row["U0_m_s"] == pytest.approx(u0, rel=1e-9)
        for need, t in seconds.items():
            assert row["ratio"][need] == pytest.approx((short_mean(u0, t)/(60*KN))**2, rel=1e-9)
        assert row["ratio"][row["given"]] == pytest.approx(1)
    assert rows[-1]["ratio"]["3 s"] == pytest.approx(1.98, abs=0.005)
    assert rows[-1]["ratio"]["30 s"] == pytest.approx(1.62, abs=0.005)


def test_gust_ratios_by_hand():
    rows = {r["basis"]: r for r in mooring.gust_ratios()}
    for knots in (20, 40, 60, 80, 100):
        row = rows[f"Froya / ISO / NPD, hourly mean {knots} kn"]
        assert row["r3"] == pytest.approx(short_mean(knots*KN, 3)/(knots*KN))
        assert row["r60"] == pytest.approx(short_mean(knots*KN, 60)/(knots*KN))
    ufc = rows["UFC (2016), non hurricane, any speed"]
    assert (ufc["r60"], ufc["r30"], ufc["r3"]) == pytest.approx((0.938/0.753, 1/0.753, 1.145/0.753))
    # UFC states its figure follows ASCE 7; the two readings agree within 0.003.
    asce = rows["ASCE 7-02 curve, any speed"]
    assert all(abs(ufc[k]-asce[k]) < 0.003 for k in ("r60", "r30", "r3"))
    # The page's crossings: 3 s ratio of 1.5 near 84 kn and the UFC value near 90 kn.
    for target, knots in ((1.5, 84), (1.145/0.753, 90)):
        assert short_mean(knots*KN, 3)/(knots*KN) == pytest.approx(target, abs=0.004)


def test_older_api_gust_factor_by_hand():
    intensity = 0.15*0.5**-0.125
    assert mooring.older_api_gust(3) == pytest.approx(1+3*intensity) == pytest.approx(1.491, abs=5e-4)
    assert mooring.older_api_gust(60) == pytest.approx(1+(3+math.log(0.05**0.6))*intensity)
    for bad in ((61, 10), (0, 10), (3, 25)):
        with pytest.raises(ValueError):
            mooring.older_api_gust(*bad)


def test_mean_to_peak_and_turbulence():
    study = mooring.spectrum_study()
    rows = mooring.mean_to_peak(study)
    u0 = hour_from(60*KN, 30)
    for row, seconds in zip(rows, (3600, 60, 30, 3)):
        assert row["formula_N"] == pytest.approx(0.6125*short_mean(u0, seconds)**2)
    assert rows[-1]["formula_N"] is None
    means = [r["record_mean_N"] for r in rows]
    assert means == sorted(means)
    values = mooring.turbulence()
    # Mean force exceeds the force of the mean speed by the squared turbulence intensity.
    assert means[0] == pytest.approx(0.6125*u0**2*(1+values["record"]**2))
    assert values["formula"] == pytest.approx(0.06*(1+0.043*u0))
    # Direct sum of the published NPD equation over 1/600 to 0.5 Hz.
    psd = lambda f: 320*(u0/10)**2/(1+(172*f*(u0/10)**-0.75)**0.468)**(5/(3*0.468))
    assert values["stated_range"] == pytest.approx(math.sqrt(sum(psd(k/3600) for k in range(6, 1801))/3600)/u0)
    assert values["stated_range"] == pytest.approx(values["formula"], rel=0.005)
    assert values["record"] > values["stated_range"]


def test_steady_range_split_quoted_on_the_page():
    force = {r["code"]: r["F_N"] for r in mooring.comparison()}
    ufc, meg4 = force["UFC (2016), non hurricane"], force["OCIMF MEG4 (2018)"]
    minute, bs = force["API RP 2SK (2005) Method 1"], force["BS 6349-1 (2000)"]
    assert [round(x) for x in (ufc-bs, ufc-meg4, minute-bs, meg4-minute)] == [161, 82, 46, 33]
    u0 = hour_from(60*KN, 30)
    assert (short_mean(u0, 60)/short_mean(u0, 600))**2 == pytest.approx(1.23, abs=0.005)


def test_method_records_cover_the_force_table():
    data = load_methods()
    labels = {label for r in data["codes"] for label in r["rows"]}
    assert labels == {r["code"] for r in mooring.comparison()}
    for record in data["codes"]:
        assert set(data["fields"]) <= set(record)
        for key in data["fields"]:
            # Own wording only: nothing presented as a quotation.
            assert not re.search(r"[\"\u201c\u201d]", record[key]["text"])
        if record["group"] != "onshore":
            assert record["speed"]["clause"] and record["steady"]["clause"]


@pytest.mark.parametrize("change", [
    ("    group: mooring\n    evidence: held", "    group: mooring\n    evidence: memory", "evidence"),
    ('squalls: {text: "not established", clause: ""}', 'squalls: {text: "not established", clause: "1"}', "missing statement"),
    ("  - id: dnv-os-e301", "  - id: api-2sk", "twice"),
])
def test_bad_records_are_refused(tmp_path, change):
    from digitalmodel.wind.mooring_codes import PATH

    old, new, message = change
    text = PATH.read_text(encoding="utf-8")
    assert old in text
    path = tmp_path/"methods.yml"
    path.write_text(text.replace(old, new, 1), encoding="utf-8")
    with pytest.raises(ValueError, match=message):
        load_methods(path)


def test_page_charts_and_html_match_the_engine():
    """The upkeep guard: rerun `python -m digitalmodel.wind.mooring_report --write` if this fails."""
    methods, rows, seeds = load_methods(), mooring.comparison(), mooring.spectrum_study()
    page = (DOCS/"mooring-wind-basis.md").read_text(encoding="utf-8")
    parts = mooring_report.generated_parts(rows, seeds, methods)
    assert mooring_report.render(page, parts) == page
    assert (DOCS/"mooring-wind-basis.html").read_text(encoding="utf-8") == render_html(page, methods, DOCS)
    charts = {"mooring-gust-ratios": mooring_report.ratio_chart(mooring.gust_ratios()),
              "mooring-mean-to-peak": mooring_report.peak_chart(mooring.mean_to_peak(seeds)),
              "mooring-forces": mooring_report.chart(rows), "mooring-waterfall": mooring_report.chart(rows, True)}
    for name, svg in charts.items():
        assert (DOCS/"figures"/f"{name}.svg").read_text(encoding="utf-8") == svg


class _Page(HTMLParser):
    def __init__(self):
        super().__init__()
        self.ids, self.described, self.tags, self.external = [], [], [], []
        self.table_text, self.in_table = "", 0

    def handle_starttag(self, tag, attrs):
        attrs = dict(attrs)
        self.tags.append(tag)
        self.in_table += tag == "table"
        if "id" in attrs:
            self.ids.append(attrs["id"])
        if attrs.get("class") == "tip":
            assert tag == "button"  # reachable by keyboard
            self.described.append(attrs["aria-describedby"])
        if tag in ("script", "link", "img", "iframe"):
            self.external.append(attrs.get("src") or attrs.get("href"))

    def handle_endtag(self, tag):
        self.in_table -= tag == "table"

    def handle_data(self, data):
        if self.in_table:
            self.table_text += data


def test_html_is_self_contained_and_tips_repeat_the_tables():
    page = _Page()
    page.feed((DOCS/"mooring-wind-basis.html").read_text(encoding="utf-8"))
    assert page.external == [None]  # one inline script, nothing fetched
    assert len(page.ids) == len(set(page.ids))
    assert page.described and set(page.described) <= set(page.ids)
    assert page.tags.count("svg") == 4
    for record in load_methods()["codes"]:
        assert f"tip-{record['id']}" in page.described
        for key in ("mooring", "speed", "steady", "dynamic"):
            assert cell(record, key) in page.table_text
    assert MISSING in page.table_text
