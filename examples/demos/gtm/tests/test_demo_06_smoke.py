# ABOUTME: Smoke test for demo_06 sacrificial-anode CP — runs the demo end-to-end on a small set.
# ABOUTME: Asserts sane outputs (anode mass > 0, monotone trends, report + JSON written).
"""demo_06 smoke test.

Run with the shared-venv PYTHONPATH command (no uv rebuild):
    PYTHONPATH=examples/demos/gtm:src \\
        .venv/bin/python -m pytest examples/demos/gtm/tests/test_demo_06_smoke.py -q
"""
from __future__ import annotations

import json
import re
from pathlib import Path

import pytest

import demo_06_marine_structure_cp as demo
from digitalmodel.cathodic_protection.marine_structure_cp import ClimateRegion


def test_single_case_sane_outputs():
    """A single CP case produces strictly positive current demand and anode mass."""
    res = demo.run_single_case(
        structure_key="4-leg jacket",
        climate=ClimateRegion.TEMPERATE,
        design_life=25.0,
        coating_profile="bare",
    )
    assert res["total_mean_current_A"] > 0
    assert res["total_anode_mass_kg"] > 0
    assert res["number_of_anodes"] >= 1
    # Anode distribution covers the demand-carrying zones and sums to the count.
    assert sum(res["anode_distribution"].values()) == res["number_of_anodes"]
    # DNV-RP-B401 is the governing standard.
    assert "B401" in res["standard"]


def test_anode_mass_increases_with_design_life():
    """Longer design life => more anode mass (same structure/climate/coating)."""
    short = demo.run_single_case("monopile", ClimateRegion.TEMPERATE, 15.0, "bare")
    long = demo.run_single_case("monopile", ClimateRegion.TEMPERATE, 40.0, "bare")
    assert long["total_anode_mass_kg"] > short["total_anode_mass_kg"]


def test_arctic_demand_exceeds_tropical():
    """Colder climate => higher mean current density => higher mean current (May 2021 Table 8-2)."""
    tropical = demo.run_single_case("4-leg jacket", ClimateRegion.TROPICAL, 25.0, "bare")
    arctic = demo.run_single_case("4-leg jacket", ClimateRegion.ARCTIC, 25.0, "bare")
    assert arctic["total_mean_current_A"] > tropical["total_mean_current_A"]


def test_pipeline_end_to_end_writes_artifacts(tmp_path):
    """The full pipeline runs the sweep and writes a non-empty HTML report + JSON results."""
    report_path = tmp_path / "report.html"
    results_path = tmp_path / "results.json"

    all_results, out_report, out_results = demo.run_pipeline(
        from_cache=False,
        output_path=report_path,
        results_path=results_path,
    )

    # 3 structures x 4 climates x 3 lives x 4 coatings = 144 cases.
    expected = (
        len(demo.STRUCTURES)
        * len(demo.CLIMATE_REGIONS)
        * len(demo.DESIGN_LIVES)
        * len(demo.COATING_PROFILES)
    )
    assert len(all_results) == expected == 144
    assert all("error" not in r for r in all_results)
    assert all(r["total_anode_mass_kg"] > 0 for r in all_results)

    # Report file written and is a real HTML document with the branded title + a chart.
    assert out_report == report_path
    assert report_path.is_file()
    html = report_path.read_text()
    assert html.startswith("<!DOCTYPE html>")
    assert "Cathodic Protection" in html
    assert "chart-zone_heatmap" in html
    assert "DNV-RP-B401" in html

    # JSON results round-trip with metadata.
    assert out_results == results_path
    data = json.loads(results_path.read_text())
    assert data["metadata"]["total_cases"] == 144
    assert data["metadata"]["backing_module"].endswith("marine_structure_cp")
    assert len(data["results"]) == 144


def test_from_cache_rebuilds_report(tmp_path):
    """--from-cache reloads the JSON and rebuilds the report without re-running the sweep."""
    report_path = tmp_path / "report.html"
    results_path = tmp_path / "results.json"

    # First a real run to populate the cache.
    demo.run_pipeline(from_cache=False, output_path=report_path, results_path=results_path)
    report_path.unlink()
    assert not report_path.exists()

    # Now from cache — report is rebuilt, JSON untouched.
    all_results, out_report, _ = demo.run_pipeline(
        from_cache=True, output_path=report_path, results_path=results_path
    )
    assert len(all_results) == 144
    assert out_report.is_file()


_EXTERNAL = re.compile(
    r"<(?:script|link)\b[^>]*\b(?:src|href)\s*=\s*[\"']?(?:https?:)?//", re.I
)


def _assert_self_contained(html: str) -> None:
    """No script or link tag loads a network resource; plotly.js is embedded.

    The embedded bundle itself mentions cdn.plot.ly in its source text, so the
    check looks at tag attributes, not substrings. Booleans keep pytest from
    diffing a 3.6 MB document on failure.
    """
    external = _EXTERNAL.search(html)
    assert external is None, external.group(0)
    head = html.split("</head>", 1)[0]
    bundle = re.search(r"<script type=\"text/javascript\">(.*?)</script>", head, re.S)
    assert bundle is not None
    assert len(bundle.group(1)) > 1_000_000  # the plotly.js bundle, about 3.6 MB
    assert ("Plotly.newPlot" in html) is True


def test_committed_report_is_self_contained():
    """#2013: the committed demo_06 report draws its charts without a network."""
    report = (
        Path(demo.__file__).resolve().parent
        / "output" / "demo_06_marine_structure_cp_report.html"
    )
    _assert_self_contained(report.read_text(encoding="utf-8"))


def test_rebuilt_report_is_self_contained(tmp_path):
    """The demo's own pipeline, rebuilt from the committed results, embeds plotly.js."""
    committed = demo.RESULTS_DIR / demo.RESULTS_NAME
    results = tmp_path / "results.json"
    results.write_bytes(committed.read_bytes())
    _, report, _ = demo.run_pipeline(
        from_cache=True, output_path=tmp_path / "report.html", results_path=results
    )
    _assert_self_contained(report.read_text(encoding="utf-8"))


# ---------------------------------------------------------------------------
# #2013: citations from the module, screening verdicts and provenance
# ---------------------------------------------------------------------------

_PLACEHOLDER = re.compile(r"\b10\.x\b|DNV-RP-B401 \(2017\)")


def test_screening_status_sized_and_error():
    """A complete case is SIZED; a raised case or a missing zone is ERROR."""
    res = demo.run_single_case("monopile", ClimateRegion.TEMPERATE, 25.0, "bare")
    assert demo.screening_status(res) == ("SIZED", [])
    assert demo.screening_status({"error": "boom"})[0] == "ERROR"
    broken = dict(res, anode_distribution={"tidal": 1})
    status, reasons = demo.screening_status(broken)
    assert status == "ERROR"
    assert "anode distribution missing" in reasons[0]


def test_governing_standard_has_no_hardcoded_fallback():
    """The edition comes from results; mixed or absent editions are refused."""
    res = demo.run_single_case("monopile", ClimateRegion.TEMPERATE, 25.0, "bare")
    assert demo.governing_standard([res]) == res["standard"]
    with pytest.raises(ValueError):
        demo.governing_standard([res, dict(res, standard="DNV-RP-B401 (2010)")])
    with pytest.raises(ValueError):
        demo.governing_standard([{"error": "boom"}])


@pytest.mark.parametrize("from_cache", [False, True])
def test_report_verdict_provenance_and_citations(tmp_path, from_cache):
    """Both fresh and cached builds carry verdicts, provenance and module editions."""
    results_path = tmp_path / "results.json"
    report_path = tmp_path / "report.html"
    if from_cache:
        committed = demo.RESULTS_DIR / demo.RESULTS_NAME
        results_path.write_bytes(committed.read_bytes())
    all_results, report, _ = demo.run_pipeline(
        from_cache=from_cache, output_path=report_path, results_path=results_path
    )
    assert all(r["screening_status"] == "SIZED" for r in all_results)
    html = report.read_text(encoding="utf-8")
    body = html.split("</head>", 1)[1]
    standard = all_results[0]["standard"]
    assert standard in body
    assert _PLACEHOLDER.search(body) is None
    assert "Screening Verdict" in body and "not a design acceptance" in body
    assert "Provenance and Inputs" in body
    assert ("--from-cache" in body) is from_cache
    assert body.count('<div class="chart-container">') >= 5
    assert "chart-anode_distribution" in body

    data = json.loads(results_path.read_text())
    assert data["metadata"]["codes"][0] == standard
    assert data["metadata"]["screening_status_counts"] == {"SIZED": 144, "ERROR": 0}
    assert all("screening_status" in r for r in data["results"])


def test_committed_artifacts_have_no_placeholder_citation():
    """No 10.x clause or hardcoded 2017 edition in the script, results or report."""
    root = Path(demo.__file__).resolve().parent
    for path in (
        Path(demo.__file__),
        demo.RESULTS_DIR / demo.RESULTS_NAME,
        root / "output" / demo.REPORT_NAME,
    ):
        text = path.read_text(encoding="utf-8")
        if path.suffix == ".html":
            text = text.split("</head>", 1)[1]
        assert _PLACEHOLDER.search(text) is None, path.name


#: May 2021 numbering of the design current-density references (#5744).
MAY_2021_REFS = ("Table 8-1", "Table 8-2", "[3.3.8]")
OLD_2010_REFS = ("Table 10-1", "Table 10-2", "Tables 10-1", "Sec. 6.3")


def test_b401_references_follow_the_edition_and_its_citations():
    res = demo.run_single_case("4-leg jacket", ClimateRegion.TEMPERATE, 25.0, "bare")
    assert res["edition_used"] == "2021"
    assert demo.b401_references([res]) == {
        "initial_final": "Table 8-1", "mean": "Table 8-2", "buried": "[3.3.8]"}
    wrong = json.loads(json.dumps(res))
    wrong["zone_details"][1]["citations"] = ["dnv-rp-b401 2021-05 Table 10-1"]
    with pytest.raises(ValueError, match="Table 10-1"):
        demo.b401_references([wrong])


def test_report_runbook_and_committed_report_cite_may_2021_numbering(tmp_path):
    report_path = tmp_path / "report.html"
    results_path = tmp_path / "results.json"
    results_path.write_bytes((demo.RESULTS_DIR / demo.RESULTS_NAME).read_bytes())
    demo.run_pipeline(from_cache=True, output_path=report_path, results_path=results_path)
    root = Path(demo.__file__).resolve().parent
    texts = {
        "rebuilt report": report_path.read_text(encoding="utf-8").split("</head>", 1)[1],
        "committed report": (root / "output" / demo.REPORT_NAME).read_text(
            encoding="utf-8").split("</head>", 1)[1],
        "runbook": (root / "docs" / "demo_06_runbook.md").read_text(encoding="utf-8"),
        "script": Path(demo.__file__).read_text(encoding="utf-8"),
    }
    for name, text in texts.items():
        for ref in OLD_2010_REFS:
            assert ref not in text, (name, ref)
    for name in ("rebuilt report", "committed report", "runbook"):
        for ref in MAY_2021_REFS:
            assert ref in texts[name], (name, ref)
    body = texts["rebuilt report"]
    assert "Table 8-1 initial/final and Table 8-2 mean, buried surfaces Sec. [3.3.8]" in body


def _cache_with_mass(tmp_path, mass):
    data = json.loads((demo.RESULTS_DIR / demo.RESULTS_NAME).read_text(encoding="utf-8"))
    data["metadata"]["anode_constants"]["anode_net_mass_kg"] = mass
    path = tmp_path / "results.json"
    path.write_text(json.dumps(data), encoding="utf-8")
    return path


def test_cached_build_echoes_saved_mass_and_flags_mismatch(tmp_path):
    results_path = _cache_with_mass(tmp_path, 250.0)
    report_path = tmp_path / "report.html"
    demo.run_pipeline(from_cache=True, output_path=report_path, results_path=results_path)
    body = report_path.read_text(encoding="utf-8").split("</head>", 1)[1]
    assert "<tr><th>Anode net mass (kg)</th><td>250</td></tr>" in body
    assert "<tr><th>Anode net mass (kg)</th><td>200</td></tr>" not in body
    assert "anode_net_mass_kg: cache 250, script 200" in body
    assert "Input mismatch" in body
    assert "whole 250 kg anodes" in body
    assert "Single anode net mass = 250 kg" in body


def test_cached_build_with_matching_inputs_reports_no_mismatch(tmp_path):
    results_path = _cache_with_mass(tmp_path, demo.ANODE_NET_MASS_KG)
    report_path = tmp_path / "report.html"
    demo.run_pipeline(from_cache=True, output_path=report_path, results_path=results_path)
    body = report_path.read_text(encoding="utf-8").split("</head>", 1)[1]
    assert "no difference from this script" in body
    assert "Input mismatch" not in body
    assert "saved with the cached results" in body


def test_provenance_formatter_prints_supplied_inputs():
    inputs = demo.demo_inputs()
    inputs["anode_constants"] = dict(inputs["anode_constants"], anode_net_mass_kg=250.0)
    html = demo._provenance_html({"inputs": inputs, "input_notes": []}, "DNV-RP-B401 (May 2021)")
    assert "<td>250</td>" in html and "<td>200</td>" not in html


def test_cached_inputs_name_missing_keys():
    inputs, notes = demo.cached_inputs({})
    assert inputs == demo.demo_inputs()
    assert all("not recorded in cache" in n for n in notes) and len(notes) == len(demo.INPUT_KEYS)


def _cache_with_reference(tmp_path, life, coating):
    """A cache whose summary was built at another reference, with the sweep axes unchanged."""
    data = json.loads((demo.RESULTS_DIR / demo.RESULTS_NAME).read_text(encoding="utf-8"))
    data["metadata"]["reference_design_life_years"] = life
    data["metadata"]["reference_coating"] = coating
    data["summary"] = demo.build_summary_table(
        data["results"], ref_life=life, ref_coating=coating).to_dict(orient="records")
    path = tmp_path / "results.json"
    path.write_text(json.dumps(data), encoding="utf-8")
    return path, data


def test_cached_build_labels_summary_and_charts_at_the_saved_reference(tmp_path):
    """#5744 round 3: a 15-year cached summary is not headed or charted as 25 years."""
    assert demo.REFERENCE_DESIGN_LIFE == 25.0 and 15.0 in demo.DESIGN_LIVES
    results_path, data = _cache_with_reference(tmp_path, 15.0, "bare")
    report_path = tmp_path / "report.html"
    all_results, _, _ = demo.run_pipeline(
        from_cache=True, output_path=report_path, results_path=results_path)
    body = report_path.read_text(encoding="utf-8").split("</head>", 1)[1]
    assert "Summary: CP Screening at 15-yr Life, bare" in body
    assert "Summary: CP Screening at 25-yr Life" not in body
    assert "(temperate, bare, 15 yr)" in body
    assert "(temperate, good-coating, 25 yr)" not in body
    assert "<tr><th>Reference design life (yr)</th><td>15</td></tr>" in body
    assert "<tr><th>Reference coating</th><td>bare</td></tr>" in body
    assert "reference_design_life_years: cache 15.0, script 25.0" in body
    assert "reference_coating: cache bare, script good-coating" in body
    assert "Input mismatch" in body
    # Chart 5 plots the 15-year bare cases that the summary holds.
    fig5 = demo.build_chart_5_anode_distribution(all_results, ref_life=15.0, ref_coating="bare")
    jacket = next(r for r in data["results"] if r["structure"] == "4-leg jacket"
                  and r["climate_region"] == "temperate" and r["design_life_years"] == 15.0
                  and r["coating_profile"] == "bare")
    stacked = sum(trace.y[0] for trace in fig5.data)
    assert stacked == sum(jacket["anode_distribution"].values())
    summary_rows = [r for r in data["summary"] if r["Structure"] == "4-leg jacket"]
    assert summary_rows and all(r["Life (yr)"] == 15 and r["Coating"] == "bare" for r in summary_rows)


def test_cached_reference_falls_back_to_the_summary_then_the_script():
    summary = [{"Life (yr)": 15, "Coating": "bare"}, {"Life (yr)": 15, "Coating": "bare"}]
    inputs = demo.demo_inputs()
    reference, notes = demo.cached_reference({}, summary, inputs)
    assert reference == {"reference_design_life_years": 15, "reference_coating": "bare"}
    assert any("taken from the cached summary" in n for n in notes)
    assert any(n.startswith("reference_design_life_years: cache 15") for n in notes)
    reference, notes = demo.cached_reference({}, [], inputs)
    assert reference == demo.demo_reference()
    assert sum("script value shown" in n for n in notes) == 2
    reference, notes = demo.cached_reference(
        {"reference_design_life_years": 30.0, "reference_coating": "good-coating"}, [], inputs)
    assert any("is not on the cached design lives" in n for n in notes)


def test_cached_build_at_the_script_reference_reports_no_mismatch(tmp_path):
    results_path, _ = _cache_with_reference(tmp_path, demo.REFERENCE_DESIGN_LIFE, demo.REFERENCE_COATING)
    report_path = tmp_path / "report.html"
    demo.run_pipeline(from_cache=True, output_path=report_path, results_path=results_path)
    body = report_path.read_text(encoding="utf-8").split("</head>", 1)[1]
    assert "Summary: CP Screening at 25-yr Life, good-coating" in body
    assert "no difference from this script" in body and "Input mismatch" not in body


def _reduced_cache(tmp_path, drop_structure="subsea PLET frame"):
    """A cache with one structure removed from the axes, results and summary."""
    data = json.loads((demo.RESULTS_DIR / demo.RESULTS_NAME).read_text(encoding="utf-8"))
    data["metadata"]["structures"] = [s for s in data["metadata"]["structures"] if s != drop_structure]
    data["results"] = [r for r in data["results"] if r["structure"] != drop_structure]
    data["summary"] = [r for r in data["summary"] if r["Structure"] != drop_structure]
    path = tmp_path / "results.json"
    path.write_text(json.dumps(data), encoding="utf-8")
    return path, data


def _capture_figures(monkeypatch):
    captured = {}
    original = demo.build_report

    def spy(fig1, fig2, fig3, fig4, *args, **kwargs):
        captured.update(fig1=fig1, fig2=fig2, fig3=fig3, fig4=fig4, fig5=kwargs.get("fig5"))
        return original(fig1, fig2, fig3, fig4, *args, **kwargs)

    monkeypatch.setattr(demo, "build_report", spy)
    return captured


def test_cached_build_plots_only_the_cached_axes(tmp_path, monkeypatch):
    """#5744 round 4: a cache without the PLET is not counted or plotted as three structures."""
    results_path, data = _reduced_cache(tmp_path)
    figs = _capture_figures(monkeypatch)
    report_path = tmp_path / "report.html"
    demo.run_pipeline(from_cache=True, output_path=report_path, results_path=results_path)
    body = report_path.read_text(encoding="utf-8").split("</head>", 1)[1]
    assert len(data["results"]) == 96
    assert "96 parametric CP screening cases across 2 structure types" in body
    assert "across 3 structure types" not in body
    kept = ["4-leg jacket", "monopile"]
    assert [t.name for t in figs["fig2"].data] == kept
    assert [t.name for t in figs["fig3"].data] == kept
    assert [t.name for t in figs["fig4"].data] == kept
    for trace in figs["fig5"].data:
        assert list(trace.x) == kept, trace.name
    # Every plotted case exists, so no value is a stand-in and nothing is flagged unavailable.
    for name in ("fig1", "fig2", "fig3", "fig4", "fig5"):
        assert not figs[name].layout.annotations, name
    assert all(v is not None for t in figs["fig3"].data for v in t.y)
    # Chart 5 keeps the jacket's real splash zero and totals the cached distribution.
    jacket = next(r for r in data["results"] if r["structure"] == "4-leg jacket"
                  and r["climate_region"] == "temperate" and r["design_life_years"] == 25.0
                  and r["coating_profile"] == "good-coating")
    by_zone = {t.name: t.y[0] for t in figs["fig5"].data}
    assert jacket["anode_distribution"]["splash"] == 0 and by_zone["Splash"] == 0
    assert sum(v for v in by_zone.values() if v is not None) == sum(jacket["anode_distribution"].values())


def test_missing_case_is_unavailable_not_zero():
    """A case on the axes but absent from the results is a gap and is named, never a zero."""
    data = json.loads((demo.RESULTS_DIR / demo.RESULTS_NAME).read_text(encoding="utf-8"))
    axes = demo.cached_inputs(data["metadata"])[0]
    drop = ("4-leg jacket", "temperate", 25.0, "good-coating")
    results = [r for r in data["results"] if (r["structure"], r["climate_region"],
               r["design_life_years"], r["coating_profile"]) != drop]
    assert len(results) == len(data["results"]) - 1
    fig1 = demo.build_chart_1_zone_heatmap(results, axes=axes)
    temperate = axes["climate_regions"].index("temperate")
    assert all(row[temperate] is None for row in fig1.data[0].z)
    assert all(row[temperate] == demo.UNAVAILABLE for row in fig1.data[0].text)
    fig2 = demo.build_chart_2_mass_vs_life(results, axes=axes)
    jacket2 = next(t for t in fig2.data if t.name == "4-leg jacket")
    assert jacket2.y[list(jacket2.x).index(25.0)] is None
    fig3 = demo.build_chart_3_climate_sensitivity(results, axes=axes)
    assert next(t for t in fig3.data if t.name == "4-leg jacket").y[temperate] is None
    fig4 = demo.build_chart_4_coating_impact(results, axes=axes)
    coating = axes["coating_profiles"].index("good-coating")
    assert next(t for t in fig4.data if t.name == "4-leg jacket").y[coating] is None
    fig5 = demo.build_chart_5_anode_distribution(results, axes=axes)
    for trace in fig5.data:
        assert trace.y[list(trace.x).index("4-leg jacket")] is None, trace.name
    for fig in (fig1, fig2, fig3, fig4, fig5):
        notes = [a.text for a in fig.layout.annotations]
        assert len(notes) == 1 and "4-leg jacket" in notes[0] and "case missing or errored" in notes[0]


# ---------------------------------------------------------------------------
# #5744 round 5: incomplete distributions and fractional lives
# ---------------------------------------------------------------------------

_REF_CASE = ("temperate", 25.0, "good-coating")


def _ref_case(results, structure):
    return next(r for r in results if r["structure"] == structure
                and (r["climate_region"], float(r["design_life_years"]), r["coating_profile"])
                == _REF_CASE)


def test_screening_rejects_null_fractional_and_mistotalled_counts():
    """A real zero is a count; null, fractions, booleans, negatives and a wrong total are not."""
    res = demo.run_single_case("4-leg jacket", ClimateRegion.TEMPERATE, 25.0, "good-coating")
    assert res["anode_distribution"] == {"splash": 0, "tidal": 4, "submerged": 133, "buried_mudline": 3}
    assert res["number_of_anodes"] == 140
    assert demo.screening_status(res) == ("SIZED", [])
    for bad in (None, 2.5, True, -1):
        broken = json.loads(json.dumps(res))
        broken["anode_distribution"]["tidal"] = bad
        status, reasons = demo.screening_status(broken)
        assert status == "ERROR", bad
        assert any("not a whole number" in r and "tidal" in r for r in reasons), (bad, reasons)
    over = json.loads(json.dumps(res))
    over["anode_distribution"]["tidal"] = 5
    status, reasons = demo.screening_status(over)
    assert status == "ERROR" and any("totals 141, not the 140" in r for r in reasons)


@pytest.mark.parametrize("variant", ["deleted", "null"])
def test_incomplete_distribution_is_error_and_a_named_gap(tmp_path, monkeypatch, variant):
    """Review round 5: a jacket distribution without a usable submerged count is not plotted."""
    data = json.loads((demo.RESULTS_DIR / demo.RESULTS_NAME).read_text(encoding="utf-8"))
    jacket = _ref_case(data["results"], "4-leg jacket")
    if variant == "deleted":
        del jacket["anode_distribution"]["submerged"]
    else:
        jacket["anode_distribution"]["submerged"] = None
    results_path = tmp_path / "results.json"
    results_path.write_text(json.dumps(data), encoding="utf-8")
    figs = _capture_figures(monkeypatch)
    report_path = tmp_path / "report.html"
    all_results, _, _ = demo.run_pipeline(
        from_cache=True, output_path=report_path, results_path=results_path)
    case = _ref_case(all_results, "4-leg jacket")
    assert case["screening_status"] == "ERROR"
    assert any("submerged" in r for r in case["screening_reasons"])
    body = report_path.read_text(encoding="utf-8").split("</head>", 1)[1]
    assert "143 of 144" in body and "1 ERROR" in body
    fig5 = figs["fig5"]
    for trace in fig5.data:
        assert trace.y[list(trace.x).index("4-leg jacket")] is None, trace.name
    notes = [a.text for a in fig5.layout.annotations]
    assert len(notes) == 1 and notes[0].startswith("Not available") and "4-leg jacket" in notes[0]
    # The other structures keep their counts, including the monopile's real splash zero.
    monopile = {t.name: t.y[list(t.x).index("monopile")] for t in fig5.data}
    assert monopile == {"Splash": 0, "Tidal": 3, "Submerged": 43, "Buried Mudline": 5}
    # Every chart that looks this case up shows a gap, never the incomplete record.
    for name in ("fig1", "fig2", "fig3", "fig4"):
        assert any("4-leg jacket" in a.text for a in figs[name].layout.annotations), name


def test_fractional_life_is_kept_in_titles_summary_and_inputs(tmp_path, monkeypatch):
    """Review round 5: a 15.75-year sweep is not shown as 15 or 16 years anywhere."""
    monkeypatch.setattr(demo, "DESIGN_LIVES", [15.0, 15.75])
    monkeypatch.setattr(demo, "REFERENCE_DESIGN_LIFE", 15.75)
    results_path = tmp_path / "results.json"
    demo.run_pipeline(from_cache=False, output_path=tmp_path / "fresh.html", results_path=results_path)
    data = json.loads(results_path.read_text(encoding="utf-8"))
    rows = [r for r in data["summary"] if r["Structure"] == "4-leg jacket" and r["Climate"] == "temperate"]
    # 229.6 A x 15.75 yr x 8760 h / (2000 A-h/kg x 0.90) = 17,598.84 kg -> 88 anodes of 200 kg.
    assert rows == [{"Structure": "4-leg jacket", "Climate": "temperate", "Life (yr)": 15.75,
                     "Coating": "good-coating", "Mean Current (A)": 229.6,
                     "Anode Mass (kg)": 17598.8, "Anodes": 88}]
    assert all(r["Life (yr)"] == 15.75 for r in data["summary"])
    # The 15-year case stays distinct: 229.6 x 15 x 8760 / 1800 = 16,760.80 kg -> 84 anodes.
    fifteen = next(r for r in data["results"] if r["structure"] == "4-leg jacket"
                   and r["climate_region"] == "temperate" and r["design_life_years"] == 15.0
                   and r["coating_profile"] == "good-coating")
    assert fifteen["number_of_anodes"] == 84
    assert fifteen["total_anode_mass_kg"] == pytest.approx(16760.80, abs=0.01)

    figs = _capture_figures(monkeypatch)
    report_path = tmp_path / "report.html"
    demo.run_pipeline(from_cache=True, output_path=report_path, results_path=results_path)
    body = report_path.read_text(encoding="utf-8").split("</head>", 1)[1]
    assert "Summary: CP Screening at 15.75-yr Life, good-coating" in body
    assert "<tr><th>Design lives (yr)</th><td>15, 15.75</td></tr>" in body
    assert "<tr><th>Reference design life (yr)</th><td>15.75</td></tr>" in body
    assert "no difference from this script" in body
    for name in ("fig1", "fig3", "fig4", "fig5"):
        title = figs[name].layout.title.text
        assert "15.75 yr)" in title and "15 yr)" not in title, (name, title)


# ---------------------------------------------------------------------------
# #5744 round 6: cached summary rebuilt after screening; unexpected zone keys
# ---------------------------------------------------------------------------

def _summary_rows(body):
    """Data rows of the report's summary table, as lists of cell texts."""
    table = body.split("Summary: CP Screening at", 1)[1].split("</table>", 1)[0]
    rows = re.findall(r"<tr>(.*?)</tr>", table, flags=re.S)
    return [re.findall(r"<td[^>]*>(.*?)</td>", row, flags=re.S) for row in rows if "<td" in row]


@pytest.mark.parametrize("variant", ["deleted", "null"])
def test_cached_summary_drops_rejected_case(tmp_path, variant):
    """Review round 6, item 1: the summary is rebuilt from the screened cache, not copied."""
    data = json.loads((demo.RESULTS_DIR / demo.RESULTS_NAME).read_text(encoding="utf-8"))
    jacket = _ref_case(data["results"], "4-leg jacket")
    if variant == "deleted":
        del jacket["anode_distribution"]["submerged"]
    else:
        jacket["anode_distribution"]["submerged"] = None
    results_path = tmp_path / "results.json"
    results_path.write_text(json.dumps(data), encoding="utf-8")
    report_path = tmp_path / "report.html"
    demo.run_pipeline(from_cache=True, output_path=report_path, results_path=results_path)
    body = report_path.read_text(encoding="utf-8").split("</head>", 1)[1]
    rows = _summary_rows(body)
    # 3 structures x 4 climates = 12 reference rows, less the rejected jacket = 11.
    assert len(rows) == 11
    assert not any(r[0] == "4-leg jacket" and r[1] == "temperate" for r in rows)
    # The ERROR case's old figures (229.6 A, 27,934.7 kg, 140 anodes) are not shown.
    assert not any("27934.7" in c or "27,934.7" in c for r in rows for c in r)
    assert "Not in the table (missing, or fails the screening check): 4-leg jacket, temperate" in body


def test_unexpected_zone_key_is_error_and_a_named_gap(tmp_path, monkeypatch):
    """Review round 6, item 2: Chart 5 never plots a count screening did not check."""
    data = json.loads((demo.RESULTS_DIR / demo.RESULTS_NAME).read_text(encoding="utf-8"))
    plet = _ref_case(data["results"], "subsea PLET frame")
    assert plet["anode_distribution"] == {"submerged": 17, "buried_mudline": 1}
    assert plet["number_of_anodes"] == 18
    plet["anode_distribution"]["tidal"] = 1  # 1 + 17 + 1 = 19 against 18 sized
    status, reasons = demo.screening_status(plet)
    assert status == "ERROR"
    assert any("unexpected zones ['tidal']" in r for r in reasons), reasons
    results_path = tmp_path / "results.json"
    results_path.write_text(json.dumps(data), encoding="utf-8")
    figs = _capture_figures(monkeypatch)
    report_path = tmp_path / "report.html"
    demo.run_pipeline(from_cache=True, output_path=report_path, results_path=results_path)
    fig5 = figs["fig5"]
    for trace in fig5.data:
        assert trace.y[list(trace.x).index("subsea PLET frame")] is None, trace.name
    notes = [a.text for a in fig5.layout.annotations]
    assert len(notes) == 1 and "subsea PLET frame" in notes[0]
    body = report_path.read_text(encoding="utf-8").split("</head>", 1)[1]
    assert "143 of 144" in body
    assert not any(r[0] == "subsea PLET frame" and r[1] == "temperate" for r in _summary_rows(body))


def test_valid_plet_keeps_absent_zones_blank(monkeypatch):
    """The valid PLET has no splash or tidal zone: blank, not zero, and still SIZED."""
    data = json.loads((demo.RESULTS_DIR / demo.RESULTS_NAME).read_text(encoding="utf-8"))
    demo.attach_screening_status(data["results"])
    fig5 = demo.build_chart_5_anode_distribution(data["results"])
    plet = {t.name: t.y[list(t.x).index("subsea PLET frame")] for t in fig5.data}
    assert plet == {"Splash": None, "Tidal": None, "Submerged": 17, "Buried Mudline": 1}


# ---------------------------------------------------------------------------
# #5744 round 7: the anode constants are shown with the precision they were sized with
# ---------------------------------------------------------------------------

@pytest.mark.parametrize("cached", [False, True])
def test_fractional_anode_mass_is_shown_as_sized(tmp_path, monkeypatch, cached):
    """Review round 7, item 1: a 199.5 kg anode is not printed as 200 kg."""
    monkeypatch.setattr(demo, "ANODE_NET_MASS_KG", 199.5)
    results_path = tmp_path / "results.json"
    demo.run_pipeline(from_cache=False, output_path=tmp_path / "fresh.html", results_path=results_path)
    report_path = tmp_path / "report.html"
    demo.run_pipeline(from_cache=cached, output_path=report_path, results_path=results_path)
    body = report_path.read_text(encoding="utf-8").split("</head>", 1)[1]
    # 229.6 A x 25 yr x 8760 h / (2000 A-h/kg x 0.90) = 27,934.67 kg; 140 x 199.5 = 27,930 kg
    # falls short, so 141 anodes (200 kg would give ceil(139.67) = 140).
    jacket = [r for r in _summary_rows(body) if r[0] == "4-leg jacket" and r[1] == "temperate"]
    assert jacket and jacket[0][-1] == "141", jacket
    assert "<tr><th>Anode net mass (kg)</th><td>199.5</td></tr>" in body
    assert "<tr><th>Anode capacity (A-h/kg)</th><td>2000</td></tr>" in body
    assert "<tr><th>Utilisation factor</th><td>0.90</td></tr>" in body
    assert "whole 199.5 kg anodes" in body
    assert "Single anode net mass = 199.5 kg" in body
    assert "no difference from this script" in body
    assert ">200</td>" not in body and "200 kg" not in body


@pytest.mark.parametrize("value, places, text", [
    (200.0, 0, "200"), (199.5, 0, "199.5"), (2000.0, 0, "2000"),
    (0.9, 2, "0.90"), (0.905, 2, "0.905"), (200.0001, 0, "200.0001"),
])
def test_exact_keeps_every_saved_digit(value, places, text):
    assert demo._exact(value, places) == text


# #2013: adversarial overclaim pass on the committed report
_OVERCLAIM = re.compile(
    r"CP[- ]design|certified|production[- ]ready|approved for|fit for purpose", re.I
)


def test_committed_report_makes_no_design_overclaim():
    """Screening labels stay screening; the 9 assumptions and the disclaimer survive."""
    html = (Path(demo.__file__).resolve().parent / "output" / demo.REPORT_NAME).read_text(
        encoding="utf-8"
    )
    body = re.sub(r"<script.*?</script>", "", html.split("</head>", 1)[1], flags=re.S)
    assert _OVERCLAIM.search(body) is None, _OVERCLAIM.search(body)
    ledger = body.split("<h2>Assumptions & Limitations</h2>", 1)[1].split("</ul>", 1)[0]
    assert ledger.count("<li>") == 9
    assert "review by a qualified CP engineer" in ledger
    assert "not a design acceptance" in body
