"""Dependency and citation contracts for the screening server."""

from pathlib import Path
import tomllib
from typing import get_args

from packaging.requirements import Requirement
import pytest

from digitalmodel.cathodic_protection._edition import Edition, standard_for_edition
from digitalmodel.cathodic_protection.b401_tables import anode_resistance_citation
from digitalmodel.deckhand_server.models import AnodeDesignInput

ROOT = Path(__file__).resolve().parents[2]


def test_fastmcp_range_excludes_incompatible_private_api():
    dependencies = tomllib.loads(
        (ROOT / "pyproject.toml").read_text(encoding="utf-8")
    )["project"]["dependencies"]
    requirement, = (
        Requirement(item) for item in dependencies
        if Requirement(item).name == "fastmcp"
    )
    assert "2.12.4" in requirement.specifier
    assert "2.12.5" in requirement.specifier
    for version in ("2.13.0", "2.14.7", "3.0.0"):
        assert version not in requirement.specifier


@pytest.mark.parametrize("edition", get_args(Edition))
def test_stand_off_schema_tracks_each_supported_edition(edition):
    description = AnodeDesignInput.model_json_schema()["properties"][
        "stand_off_clearance_m"
    ]["description"]
    citation = anode_resistance_citation(edition)
    assert f"{standard_for_edition(edition)}, {citation.section}" in description
    assert "Cathodic protection design" in description
    assert "Anode resistance" in description
