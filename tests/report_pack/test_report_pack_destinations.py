"""Report-pack outputs never replace a file the pack reads (#2315)."""

import hashlib
import os
from pathlib import Path

import pytest
import yaml

from digitalmodel.report_pack.workflow import ReportPackConfigError, router

from .test_report_pack import TINY_SVG, _base_settings, _cfg

OUTPUTS = (
    "case_report.md",
    "case_report.html",
    "case_citations.json",
    "case_manifest.json",
    "report-layer-manifest.json",
)


def _tree_digest(root: Path) -> dict[str, str]:
    return {
        p.relative_to(root).as_posix(): hashlib.sha256(p.read_bytes()).hexdigest()
        for p in sorted(root.rglob("*"))
        if p.is_file()
    }


def _write_case(tmp_path, settings):
    (tmp_path / "case.yml").write_text(
        yaml.safe_dump({"report_pack": settings}), encoding="utf-8"
    )


def _assert_refused(tmp_path, settings, before_created=()):
    _write_case(tmp_path, settings)
    before = _tree_digest(tmp_path)
    with pytest.raises(ReportPackConfigError, match="must be distinct"):
        router(_cfg(tmp_path, settings))
    assert _tree_digest(tmp_path) == before
    out = tmp_path / "results"
    for name in OUTPUTS:
        if name not in before_created:
            assert not (out / name).exists(), name


def _csv_at(tmp_path, settings, relative):
    """Point the results table at ``relative`` (a copy of the test CSV)."""
    target = tmp_path / relative
    target.parent.mkdir(parents=True, exist_ok=True)
    target.write_bytes((tmp_path / "data" / "results.csv").read_bytes())
    settings["results"]["tables"][0]["csv"] = relative


@pytest.mark.parametrize(
    "relative",
    [
        "results/case_report.md",
        "results/case_manifest.json",
        "results/report-layer-manifest.json",
        "results/../results/case_citations.json",
        "results/case_report.html.",
    ],
)
def test_csv_named_as_an_output_is_refused(tmp_path, relative):
    settings = _base_settings(tmp_path)
    _csv_at(tmp_path, settings, relative)
    name = Path(relative).name
    _assert_refused(tmp_path, settings, before_created=(name,))


def test_case_only_alias_of_an_output_is_refused(tmp_path):
    settings = _base_settings(tmp_path)
    _csv_at(tmp_path, settings, "results/CASE_REPORT.HTML")
    _assert_refused(tmp_path, settings)


def test_pdf_destination_is_refused_unless_pdf_is_off(tmp_path):
    settings = _base_settings(tmp_path)
    _csv_at(tmp_path, settings, "results/case_report.pdf")
    settings["pdf"] = "auto"
    _assert_refused(tmp_path, settings)


def test_pdf_destination_is_free_when_pdf_is_off(tmp_path):
    settings = _base_settings(tmp_path)
    _csv_at(tmp_path, settings, "results/case_report.pdf")
    router(_cfg(tmp_path, settings))
    assert (tmp_path / "results" / "case_report.md").is_file()


@pytest.mark.parametrize("kind", ["section", "appendix"])
def test_content_file_named_as_an_output_is_refused(tmp_path, kind):
    settings = _base_settings(tmp_path)
    content = tmp_path / "results" / "case_report.md"
    content.parent.mkdir()
    content.write_text("Scope text from a file.\n", encoding="utf-8")
    entry = settings["sections"][0] if kind == "section" else settings["appendices"][0]
    del entry["content"]
    entry["content_file"] = "results/case_report.md"
    _assert_refused(tmp_path, settings, before_created=("case_report.md",))


def test_output_hard_linked_to_a_figure_is_refused(tmp_path):
    settings = _base_settings(tmp_path)
    figure = tmp_path / "data" / "plot.svg"
    figure.write_text(TINY_SVG, encoding="utf-8")
    settings["results"]["figures"] = [{"title": "Plot", "path": "data/plot.svg"}]
    (tmp_path / "results").mkdir()
    os.link(figure, tmp_path / "results" / "case_report.html")
    _assert_refused(tmp_path, settings, before_created=("case_report.html",))


def test_output_hard_linked_to_the_config_file_is_refused(tmp_path):
    settings = _base_settings(tmp_path)
    _write_case(tmp_path, settings)
    (tmp_path / "results").mkdir()
    os.link(tmp_path / "case.yml", tmp_path / "results" / "case_manifest.json")
    _assert_refused(tmp_path, settings, before_created=("case_manifest.json",))


def test_regeneration_over_earlier_outputs_still_succeeds(tmp_path):
    settings = _base_settings(tmp_path)
    router(_cfg(tmp_path, settings))
    first = _tree_digest(tmp_path / "results")
    router(_cfg(tmp_path, settings))
    assert _tree_digest(tmp_path / "results") == first


def test_shared_input_and_unread_appendix_listing_are_not_refused(tmp_path):
    """Two tables may read one CSV, and appendix ``files`` are listed, not read."""
    settings = _base_settings(tmp_path)
    settings["results"]["tables"].append(
        {"title": "Again", "csv": "data/results.csv"}
    )
    settings["appendices"][1]["files"] = ["results/case_manifest.json"]
    router(_cfg(tmp_path, settings))
    assert (tmp_path / "results" / "case_manifest.json").is_file()
