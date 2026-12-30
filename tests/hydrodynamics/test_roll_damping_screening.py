"""Tests for the input-driven roll damping screening driver and the report helpers."""

from __future__ import annotations

import json
import runpy
from pathlib import Path

import pytest
import yaml

from digitalmodel.hydrodynamics import roll_damping_report as rr
from digitalmodel.hydrodynamics import roll_damping_screening as rs

REPO = Path(__file__).resolve().parents[2]
EXAMPLE_DIR = REPO / "examples" / "hydrodynamics" / "roll_damping"
EXAMPLE = EXAMPLE_DIR / "generic_barge_screening.yml"
EXPECTED = EXAMPLE_DIR / "generic_barge_screening.results.json"
NOTE = EXAMPLE_DIR / "generic_barge_screening_note.md"
STUDY = REPO / "docs" / "domains" / "hydrodynamics" / "roll-damping" / "study.json"
# Vendored frontmatter-only wiki fixtures (shared with tests/citations/).
CITATION_ROOT = Path(__file__).resolve().parents[1] / "citations" / "fixtures"



@pytest.fixture(scope="module")
def results():
    return rs.screening(rs.load_input(EXAMPLE), CITATION_ROOT)


def _assert_same(actual, expected, path="results"):
    if isinstance(expected, dict):
        assert isinstance(actual, dict) and set(actual) == set(expected), path
        for k in expected:
            _assert_same(actual[k], expected[k], f"{path}.{k}")
    elif isinstance(expected, list):
        assert isinstance(actual, list) and len(actual) == len(expected), path
        for i, (a, e) in enumerate(zip(actual, expected)):
            _assert_same(a, e, f"{path}[{i}]")
    elif isinstance(expected, float):
        assert actual == pytest.approx(expected, rel=1e-12, abs=1e-15), path
    else:
        assert actual == expected, path


# --------------------------------------------------------------------------
# Stored expected results
# --------------------------------------------------------------------------
def test_example_reproduces_stored_expected_json(results):
    _assert_same(results, json.loads(EXPECTED.read_text(encoding="utf-8")))


def test_cli_writes_the_stored_expected_json(tmp_path):
    out = tmp_path / "results.json"
    assert rs.main([str(EXAMPLE), "--out", str(out), "--citation-root", str(CITATION_ROOT)]) == 0
    _assert_same(json.loads(out.read_text(encoding="utf-8")), json.loads(EXPECTED.read_text(encoding="utf-8")))


def test_cli_note_and_html_go_together(tmp_path):
    with pytest.raises(SystemExit):
        rs.main([str(EXAMPLE), "--out", str(tmp_path / "r.json"), "--note", str(NOTE)])


# --------------------------------------------------------------------------
# Cross-checks
# --------------------------------------------------------------------------
def test_base_matches_the_generic_report_illustrative_barge(results):
    study = json.loads(STUDY.read_text(encoding="utf-8"))["illustrative"]["barge"]
    assert results["base"]["pct_critical"] == pytest.approx(study["base"]["z"], rel=1e-12)
    assert results["base"]["Tn_s"] == pytest.approx(study["base"]["Tn"], rel=1e-12)
    rows = {r["label"]: r for r in study["rows"]}
    for case, label in (("kg_p10", "KG +10 %"), ("kg_m10", "KG -10 %"), ("kxx_p10", "kxx +10 %"),
                        ("a040", "A44 0.40 I (base 0.25 I)"), ("bk03", "Bilge keel 0.3 m over 0.5 L (none at base)")):
        assert results["cases"][case]["pct_critical"] == pytest.approx(rows[label]["z"], rel=1e-12), case


def test_components_sum_to_total(results):
    for r in [results["base"], *results["cases"].values()]:
        assert r["eddy_pct"] + r["friction_pct"] + r["bilge_keel_pct"] == pytest.approx(r["pct_critical"], rel=1e-12)
        assert r["B44_MNms"] == pytest.approx(r["pct_critical"] / 100 * r["critical_MNms"], rel=1e-12)


def test_roll_period_back_solve_hits_the_target(results):
    tp = results["target_roll_period"]
    assert tp["case"]["Tn_s"] == pytest.approx(tp["roll_period_s"], rel=1e-12)
    assert tp["amplitude_sweep"]["10"] == pytest.approx(tp["case"]["pct_critical"], rel=1e-15)


def test_target_damping_amplitude_and_b44(results):
    t, b = results["target_damping"], results["base"]
    assert t["B44_MNms"] == pytest.approx(t["damping_pct"] / 100 * b["critical_MNms"], rel=1e-15)
    data = rs.load_input(EXAMPLE)
    hull, base = rs.build_hull(data)
    r = rs.run_case(hull, dict(base, roll_amplitude_deg=t["amplitude_deg"]), CITATION_ROOT)
    assert r["pct_critical"] == pytest.approx(t["damping_pct"], rel=1e-10)


def test_grid_is_full_factorial_and_contains_the_base(results):
    assert len(results["grid"]) == 3 * 3 * 2 * 3
    base = [g for g in results["grid"] if g["inputs"] == results["base"]["inputs"]]
    assert len(base) == 1 and base[0]["pct_critical"] == results["base"]["pct_critical"]
    lo, hi = results["grid_range_pct"]
    assert lo == min(g["pct_critical"] for g in results["grid"]) and hi > lo


def test_sectional_formula_falls_with_bilge_radius(results):
    vals = list(results["rounded_bilge_sectional_pct"].values())
    assert list(results["rounded_bilge_sectional_pct"]) == ["0.05 m", "0.3 m", "0.6 m", "1 m"]
    assert all(a > b for a, b in zip(vals, vals[1:]))
    assert vals[0] < results["base"]["eddy_pct"]


def test_bilge_keel_length_fraction_and_flags(results):
    bk = results["cases"]["bk03"]
    assert bk["inputs"]["bilge_keel_length_m"] == pytest.approx(50.0)
    assert bk["bilge_keel_pct"] > 0 and bk["eddy_pct"] == results["base"]["eddy_pct"]
    assert results["base"]["flags"] == []
    assert results["base"]["inputs"]["kg"] == "7 m"


# --------------------------------------------------------------------------
# Input parsing
# --------------------------------------------------------------------------
def test_units_and_factors_apply_in_the_stated_unit():
    q = rs.parse_length("x", "28 ft")
    assert q.si == pytest.approx(8.5344, abs=1e-12)
    f = rs.parse_length("x", {"factor": 0.85}, q)
    assert f.unit == "ft" and f.si == (28 * 0.85) * 0.3048
    assert rs.parse_length("x", 3.0).si == 3.0
    assert rs.parse_value("added_inertia_fraction", {"factor": 2.0}, 0.2) == 0.4


@pytest.mark.parametrize("raw", ["28 yd", "ft 28", "abc ft", True, float("nan"), {"factor": 1.0}])
def test_bad_lengths_are_rejected(raw):
    with pytest.raises(rs.ScreeningInputError):
        rs.parse_length("x", raw)


def _with(tmp_path, change):
    data = yaml.safe_load(EXAMPLE.read_text(encoding="utf-8"))
    change(data)
    p = tmp_path / "in.yml"
    p.write_text(yaml.safe_dump(data), encoding="utf-8")
    return p


def test_imperial_input_gives_the_same_result(tmp_path):
    def to_ft(d):
        d["hull"] = {"length": f"{100 / 0.3048!r} ft", "beam": f"{30 / 0.3048!r} ft",
                     "draft": f"{5 / 0.3048!r} ft", "block_coefficient": 1.0}
        d["mass"]["kg"] = f"{7 / 0.3048!r} ft"
        for k in ("sensitivity_grid", "cases", "rounded_bilge_sectional", "targets", "amplitude_sweep_deg"):
            d.pop(k)
    data = rs.load_input(_with(tmp_path, to_ft))
    r = rs.screening(data, CITATION_ROOT)
    assert r["base"]["pct_critical"] == pytest.approx(19.211624833826814, rel=1e-9)


def test_displaced_volume_sets_the_block_coefficient(tmp_path):
    def by_volume(d):
        d["hull"].pop("block_coefficient")
        d["hull"]["displaced_volume"] = 13500.0
    r = rs.screening(rs.load_input(_with(tmp_path, by_volume)), CITATION_ROOT)
    assert r["hull"]["block_coefficient"] == pytest.approx(0.9, rel=1e-15)
    assert r["hull"]["displaced_volume_m3"] == pytest.approx(13500.0, rel=1e-15)


@pytest.mark.parametrize("change, message", [
    (lambda d: d.update(schema="other/1"), "schema"),
    (lambda d: d.update(extra=1), "unknown keys"),
    (lambda d: d["hull"].update(displaced_volume=15000.0), "exactly one"),
    (lambda d: d["cases"].update(bad={"draft": 4.0}), "unknown keys"),
    (lambda d: d["mass"].update(kg=30.0), "GM"),
])
def test_bad_inputs_are_rejected(tmp_path, change, message):
    with pytest.raises(rs.ScreeningInputError, match=message):
        rs.screening(rs.load_input(_with(tmp_path, change)), CITATION_ROOT)


# --------------------------------------------------------------------------
# Report helpers
# --------------------------------------------------------------------------
def test_lookup_handles_keys_with_dots(results):
    assert rr.lookup(results, "rounded_bilge_sectional_pct.0.6 m") == results["rounded_bilge_sectional_pct"]["0.6 m"]
    assert rr.lookup(results, "cases.bk03.pct_critical") == results["cases"]["bk03"]["pct_critical"]
    assert rr.lookup(results, 11.2) == 11.2
    with pytest.raises(KeyError):
        rr.lookup(results, "cases.nope.pct_critical")


def test_figures_from_the_example_input(results):
    figs = rr.figures_from_input(rs.load_input(EXAMPLE), results)
    assert set(figs) == {"amp", "cases"}
    amp, cases = figs["amp"](), figs["cases"]()
    assert amp.startswith("<svg") and amp.count("<circle") == 16 and "kxx for T_n 8 s" in amp
    assert cases.count('<rect class="sv-s') == 7 and f"{results['base']['pct_critical']:.1f}" in cases


def test_chart_helpers_without_markdown():
    assert rr.nice_ticks(0, 35, 6) == [0, 10, 20, 30]
    assert rr.nice_ticks(0, 15, 5) == [0, 5, 10, 15]
    svg = rr.deviation_chart([("a", 5.0, "green"), ("b", -40.0, "red")], "t", 10, 25)
    assert "Green" in svg and "Red" in svg
    with pytest.raises(ValueError):
        rr.figure_from_spec({"type": "pie"}, {})


def test_note_html_from_input_results_and_text(results, tmp_path):
    pytest.importorskip("markdown")
    out = tmp_path / "note.html"
    page = rr.build_note(rs.load_input(EXAMPLE), results, NOTE, out)
    assert out.read_text(encoding="utf-8") == page
    assert page.count("<figure><svg") == 2 and "{{FIG" not in page
    assert "<title>Generic barge roll damping screening</title>" in page


def test_unknown_figure_in_text_is_an_error():
    pytest.importorskip("markdown")
    with pytest.raises(KeyError, match="not defined"):
        rr.render_html("{{FIG:missing}}", {}, "t")


def test_reproduction_figure_without_q6(monkeypatch):
    study = runpy.run_path(str(EXAMPLE_DIR / "generic_roll_damping_study.py"))
    monkeypatch.setenv("LLM_WIKI_PATH", str(CITATION_ROOT))
    rows = study["reproduction_verdicts"](study["reproduction"](None))
    builder = runpy.run_path(str(STUDY.with_name("build_report.py")))
    monkeypatch.setitem(builder["S"], "reproduction_verdicts", rows)
    figure = builder["fig_reproduction"]()
    chart, caption = figure.split("<figcaption>")
    assert chart.count('rx="3"><title>') == 8
    assert "Ungraded" in caption and "Row 9" in caption and "Row 10" in caption
    assert "C_M 0.95" in caption and "C_M 0.99" in caption


def test_direct_screening_rejects_misplaced_amplitude():
    data = rs.load_input(EXAMPLE)
    with pytest.raises(rs.ScreeningInputError, match="roll_amplitude_deg"):
        rs.screening(dict(data, roll_amplitude_deg=2), CITATION_ROOT)


def test_direct_screening_default_and_nested_amplitude():
    """Synthetic sharp-bilge box without keels, separate from the 100 m example."""
    data = {
        "schema": rs.SCHEMA,
        "environment": {"rho": 1025.0, "nu": 1.19e-6, "g": 9.80665},
        "hull": {"length": 80, "beam": 20, "draft": 4, "block_coefficient": 1},
        "mass": {"kg": 4, "gm": "box", "kxx": 7, "added_inertia_fraction": 0.2},
    }
    default = rs.screening(data, CITATION_ROOT)["base"]
    with pytest.raises(rs.ScreeningInputError, match="roll_amplitude_deg"):
        rs.screening(dict(data, roll_amplitude_deg=2), CITATION_ROOT)
    nested = rs.screening(dict(data, base={"roll_amplitude_deg": 2}), CITATION_ROOT)["base"]

    # GM = 2 + 20²/(12 × 4) − 4 = 19/3 m. In MN·m·s/rad, eddy + friction
    # is 126.001341591 + 0.477117756 at 10° and 25.200268318 + 0.243176842 at 2°.
    assert default["critical_MNms"] == pytest.approx(792.864565638, rel=1e-10)
    assert default["inputs"]["roll_amplitude_deg"] == 10
    assert nested["inputs"]["roll_amplitude_deg"] == 2
    assert default["pct_critical"] == pytest.approx(15.952088771425, rel=1e-10)
    assert nested["pct_critical"] == pytest.approx(3.209053130050, rel=1e-10)


def test_boolean_deviation_is_ungraded():
    assert "not evaluated" in rr.deviation_chart([("A", False, "green")], "X", 10, 20)


@pytest.mark.parametrize("value", [True, float("nan"), float("inf")])
def test_damping_bar_requires_finite_measurement(value):
    spec = dict(type="hbar", rows=[dict(label="A", value="x")],
                title="Damping", xlabel="%", xrange=[0, 10])
    with pytest.raises(ValueError):
        rr.figure_from_spec(spec, {"x": value})


@pytest.mark.parametrize("alias", ["direct", "hard", "symbolic"])
def test_report_preserves_markdown_and_results(tmp_path, alias):
    md = tmp_path / "note.md"
    md.write_bytes(b"# Case")
    data = {}
    results = {"calculation_input_sha256": rs.calculation_input_digest(data)}
    source = tmp_path / "results.json"
    content = json.dumps(results).encode()
    source.write_bytes(content)
    out = tmp_path / "note.html"
    if alias == "hard":
        out.hardlink_to(source)
    elif alias == "symbolic":
        out.symlink_to(source)
    with pytest.raises(ValueError, match="output"):
        if alias == "direct":
            rr.build(md, md, {}, "Report")
        else:
            rr.build_note(data, results, md, out, source_paths=[source])
    assert source.read_bytes() == content
    assert md.read_bytes() == b"# Case"
