"""Code method records, averaging-period comparisons and the generated HTML edition."""
import math
import re
from html.parser import HTMLParser
from pathlib import Path

import pytest

from digitalmodel.wind import mooring, mooring_report
from digitalmodel.wind.mooring_codes import MISSING, cell, load_methods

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
    assert (DOCS/"mooring-wind-basis.html").read_text(encoding="utf-8") == mooring_report.html_page(page, methods)
    charts = mooring_report.figures(rows, seeds)
    assert {"mooring-gust-ratios", "mooring-mean-to-peak", "mooring-forces", "mooring-waterfall"} <= set(charts)
    for name, svg in charts.items():
        assert (DOCS/"figures"/f"{name}.svg").read_text(encoding="utf-8") == svg
        assert f"figures/{name}.svg" in page  # every figure is on the page


class _Page(HTMLParser):
    def __init__(self):
        super().__init__()
        self.ids, self.described, self.tags, self.external, self.links = [], [], [], [], []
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
        if tag == "a" and attrs.get("href", "").startswith("#"):
            self.links.append(attrs["href"][1:])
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
    assert page.external == [None, None]  # the animation's record (JSON) and one inline script, nothing fetched
    assert len(page.ids) == len(set(page.ids))
    assert page.described and set(page.described) <= set(page.ids)
    # Every figure, plus the animation.
    figures = re.findall(r"\]\(figures/[a-z-]+\.svg\)", (DOCS/"mooring-wind-basis.md").read_text(encoding="utf-8"))
    assert page.tags.count("svg") == len(figures) + 1
    # Each figure links to its table, and each link lands on an anchor of the page.
    assert page.links and set(page.links) <= set(page.ids)
    for n in range(1, 11):
        assert f"figure-{n}" in page.ids
    for n in range(1, 14):
        assert f"table-{n}" in page.ids
    for record in load_methods()["codes"]:
        assert f"tip-{record['id']}" in page.described
        for key in ("mooring", "speed", "steady", "dynamic"):
            assert cell(record, key) in page.table_text
    assert MISSING in page.table_text


def test_averaging_trace_is_seed_0_of_the_study():
    speed, rows = mooring.averaging_trace()
    seed0 = mooring.spectrum_study()[0]
    by = {r["period"]: r for r in rows}
    assert [r["period"] for r in rows] == ["1 h", "10 min", "1 min", "30 s", "3 s"]
    assert by["1 h"]["record_m_s"] == pytest.approx(seed0["mean_m_s"])
    for period, key in (("1 min", "max_60s_m_s"), ("30 s", "max_30s_m_s"), ("3 s", "max_3s_m_s")):
        assert by[period]["record_m_s"] == pytest.approx(seed0[key])
    u0 = hour_from(60*KN, 30)
    for r in rows:
        assert r["formula_m_s"] == pytest.approx(short_mean(u0, r["seconds"]))
        assert r["formula_N"] == pytest.approx(0.6125*r["formula_m_s"]**2)
        assert r["end_s"] - r["start_s"] == pytest.approx(r["seconds"])
        # The window found is the stated mean of the record.
        n0, n1 = int(r["start_s"]/0.5), int(r["end_s"]/0.5)
        assert speed[n0:n1].mean() == pytest.approx(r["record_m_s"])
    values = [r["record_m_s"] for r in rows]
    assert values == sorted(values)  # shorter period, higher largest mean


def test_mixup_trace_reproduces_the_table_ratio():
    a, b = mooring.mixup_trace()
    assert a["U30_m_s"] == pytest.approx(60*KN)
    assert b["U0_m_s"] == pytest.approx(60*KN)
    assert b["U30_m_s"] == pytest.approx(short_mean(60*KN, 30))
    assert b["ratio"] == pytest.approx(mooring.period_mixup()[-1]["ratio"]["30 s"])
    assert b["F30_N"] == pytest.approx(947.29, abs=0.01)


def test_spread_about_the_governing_code_by_hand():
    table = mooring_report.spread_table(mooring.comparison())
    for code, pct in (("BS 6349-1 (2000)", "-13.5 %"), ("API RP 2SK (2005) Method 1", "-5.6 %"),
                      ("UFC (2016), non hurricane", "+14.1 %"), ("UFC (2016), hurricane", "+29.8 %")):
        assert re.search(rf"\| {re.escape(code)} \| [0-9.]+ \| {re.escape(pct)} \|", table)
    # Full precision: 757.18/583.56 = 1.2975, so 29.8 %, not 29.7 % from rounded forces.
    u0 = hour_from(60*KN, 30)
    assert (u0/0.706)**2/(60*KN)**2 - 1 == pytest.approx(0.29752, abs=1e-5)


def test_choice_tree_names_held_codes_and_every_leaf_is_reachable():
    from digitalmodel.wind.mooring_figures import CHOICE_GROUPS, CHOICES, choose_chart, choose_widget

    held = {r["code"] for r in load_methods()["codes"]}
    ids = [c[0] for c in CHOICES]
    assert len(ids) == len(set(ids))
    assert {c[1] for c in CHOICES} == set(CHOICE_GROUPS)
    for leaf_id, group, case, code, wind, clause, watch in CHOICES:
        names = [n.split(" Method")[0] for n in code.split("; ")]
        assert all(n in held for n in names), code
        assert re.search(r"p\d", clause), clause  # every leaf gives a page
        assert not re.search(r"[\"\u201c\u201d]", wind + watch)  # own wording, no quotation
    svg, widget = choose_chart(), choose_widget(9)
    for leaf_id in ids:
        assert f'data-leaf="{leaf_id}"' in svg
        assert f'data-leaf="{leaf_id}"' in widget and f'id="choice-{leaf_id}"' in widget


def test_decision_tree_first_node_is_the_design_intent():
    """Revision 6: the design intent, standard or project-specific, is the first decision."""
    from digitalmodel.wind.mooring_figures import CHOICE_GROUPS, CHOICES, GROUP_INTENT, INTENTS, choose_chart, choose_widget

    assert list(INTENTS) == ["standard", "project"]
    assert set(GROUP_INTENT) == set(CHOICE_GROUPS) and set(GROUP_INTENT.values()) == set(INTENTS)
    svg, widget = choose_chart(), choose_widget(9)
    # First node drawn after the title is the design-intent root, before any intent, group or leaf.
    first = re.search(r'<g id="choose-([a-z0-9-]+)"', svg)
    assert first[1] == "intent" and 'data-node="design-intent"' in svg[first.start():first.start() + 80]
    assert "Set the design" in svg[first.start():svg.index("</g>", first.start())]
    # The picker's first question is the intent, before what is moored.
    questions = re.findall(r'<p class="q"><strong>(.*?)</strong>', widget)
    assert questions[0].startswith("1. Set the design intent") and questions[1].startswith("2. What is moored")
    # Standard leads only to the MEG4 and PIANC steady branch.
    standard = [c for c in CHOICES if GROUP_INTENT[c[1]] == "standard"]
    assert {c[3] for c in standard} == {"OCIMF MEG4", "PIANC WG 153B"}
    assert all("steady" in c[4] for c in standard)
    # Project-specific keeps the existing code choices, including the dynamic ones.
    project = {c[0] for c in CHOICES if GROUP_INTENT[c[1]] == "project"}
    assert {"pianc", "ufc", "ufc-dynamic", "bs", "api2sk-perm", "api2sk-mobile", "member", "structure", "building", "squall"} == project
    for leaf_id in project | {c[0] for c in standard}:
        intent = GROUP_INTENT[next(c[1] for c in CHOICES if c[0] == leaf_id)]
        assert f'data-leaf="{leaf_id}" data-intent="{intent}"' in svg
    # The page sets the intent as step 1, before the code.
    page = (DOCS/"mooring-wind-basis.md").read_text(encoding="utf-8")
    steps = page[page.index("## How to choose a code"):]
    assert steps.index("1. **Set the design intent") < steps.index("2. **Take the code")
