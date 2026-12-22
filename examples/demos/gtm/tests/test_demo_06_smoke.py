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
    """Colder climate => higher current density => higher mean current (Table 10-1)."""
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
