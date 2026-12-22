"""Exercise complete spec lookup independently of the Jinja fragment library."""

from pathlib import Path

import pytest
import yaml

from digitalmodel.workflows.agents.orcaflex import spec_templates

ROOT = Path(__file__).resolve().parents[4]
LIBRARY = ROOT / "docs/domains/orcaflex/library/templates"


def test_catalogue_coverage_away_from_checkout(monkeypatch, tmp_path):
    monkeypatch.chdir(tmp_path)
    catalogue = yaml.safe_load((LIBRARY / "catalog.yaml").read_text(encoding="utf-8"))
    specs = {path for path in LIBRARY.glob("*/spec.yml")}
    assert specs
    assert {LIBRARY / row["path"] for row in catalogue["templates"]} == specs
    for row in catalogue["templates"]:
        path = spec_templates.get_orcaflex_template(row["name"])
        assert path == LIBRARY / row["path"]
        assert yaml.safe_load(path.read_text(encoding="utf-8"))["metadata"]["name"]


@pytest.mark.parametrize("query, expected", [
    ("riser", "riser_catenary"),
    ("mooring", "mooring_buoy"),
    ("jumper", "jumper_rigid_subsea"),
    ("installation", "installation_subsea"),
    ("pipeline", "pipeline_installation"),
    ("vessel", "wind_turbine_fixed"),
    (" Riser-Lazy-Wave ", "riser_lazy_wave"),
])
def test_lookup_examples(query, expected):
    assert spec_templates.get_orcaflex_template(query) == LIBRARY / expected / "spec.yml"


@pytest.mark.parametrize("query", ["", "hull", "../riser_catenary"])
def test_unknown_query_lists_catalogue_choices(query):
    with pytest.raises(ValueError, match="riser_catenary"):
        spec_templates.get_orcaflex_template(query)


def test_catalogue_cannot_substitute_another_template(monkeypatch, tmp_path):
    monkeypatch.setattr(spec_templates, "_LIBRARY", tmp_path)
    (tmp_path / "catalog.yaml").write_text(
        "templates: [{name: riser_catenary, path: catalog.yaml}]", encoding="utf-8"
    )
    with pytest.raises(ValueError, match="Unexpected catalogue path"):
        spec_templates.get_orcaflex_template("riser")
