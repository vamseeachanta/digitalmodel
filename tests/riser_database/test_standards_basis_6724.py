"""API RP 16Q crosswalk metadata, getter clause locators and override domains (#6724).

Values and clause numbers only; no standard text. Standalone: vendored fixture
wiki pages and repository files.
"""

from __future__ import annotations

import csv
import datetime as dt
import math
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.riser_database import getters

REPO = Path(__file__).resolve().parents[2]
FIXTURES = REPO / "tests" / "citations" / "fixtures"
CROSSWALK = REPO / "data" / "riser_database" / "standards_crosswalk.csv"
SOURCES = REPO / "scripts" / "riser_database" / "sources.yml"
DOC = REPO / "docs" / "riser_database.md"


def _crosswalk_16q() -> dict[str, str]:
    with CROSSWALK.open(newline="", encoding="utf-8") as fh:
        return {row["code_id"]: row for row in csv.DictReader(fh)}["api-rp-16q"]


def test_crosswalk_16q_revision_matches_getter_edition():
    spec = yaml.safe_load(SOURCES.read_text(encoding="utf-8"))
    seed = {r["code_id"]: r for r in spec["crosswalk_rows"]}["api-rp-16q"]
    edition = getters._API_RP_16Q_CITATION_TEMPLATE["revision"]
    assert _crosswalk_16q()["registry_revision"] == edition
    assert str(seed["registry_revision"]) == edition
    assert "pending" not in _crosswalk_16q()["note"]


def test_16q_factor_getters_cite_clause_3_3_2():
    for getter in (getters.get_tension_weight_factor, getters.get_buoyancy_tension_factor):
        assert getter(repo_root=FIXTURES).citation.section.startswith("Sec.3.3.2 ")


@pytest.mark.parametrize("kind", ["mean", "max"])
def test_flexjoint_limit_cites_table_3_1(kind):
    section = getters.get_flexjoint_angle_limit(kind, repo_root=FIXTURES).citation.section
    assert section.startswith("Sec.3.3.2, Table 3.1 ")


def test_von_mises_basis_marked_assumed():
    citation = getters.get_von_mises_design_factor(repo_root=FIXTURES).citation
    assert "assumed" in citation.section


_CALLS = {
    "f_wt": lambda v: getters.get_tension_weight_factor(override=v, repo_root=FIXTURES),
    "f_bt": lambda v: getters.get_buoyancy_tension_factor(override=v, repo_root=FIXTURES),
    "vm": lambda v: getters.get_von_mises_design_factor(override=v, repo_root=FIXTURES),
    "fj": lambda v: getters.get_flexjoint_angle_limit("max", override=v, repo_root=FIXTURES),
}
_BAD = [math.nan, math.inf, -1.0, 0.0, True, np.bool_(True), 1 + 0j, "1.1",
        dt.timedelta(1), dt.datetime(2026, 1, 1), np.ma.masked,
        np.float32("nan"), np.int32(-1), np.int32(0), [0.5]]


@pytest.mark.parametrize("name", sorted(_CALLS))
@pytest.mark.parametrize("bad", _BAD, ids=repr)
def test_override_refuses_values_outside_domain(name, bad):
    with pytest.raises((TypeError, ValueError)):
        _CALLS[name](bad)


@pytest.mark.parametrize("name", sorted(_CALLS))
def test_override_accepts_numpy_scalars(name):
    assert _CALLS[name](np.float32(0.5)).value == 0.5
    assert _CALLS[name](np.int32(1)).value == 1.0
    if name in ("f_wt", "fj"):
        assert _CALLS[name](np.int32(2)).value == 2.0


# Upper bounds from #6860: f_bt is a loss factor in (0, 1]; DF in (0, 1];
# the flex-joint angle in (0, 90] deg. f_wt has no upper bound.
_UPPER = {"f_bt": 1.0, "vm": 1.0, "fj": 90.0}


@pytest.mark.parametrize("name", sorted(_UPPER))
def test_override_upper_bound_inclusive(name):
    top = _UPPER[name]
    assert _CALLS[name](top).value == top
    assert _CALLS[name](np.int32(int(top))).value == top
    with pytest.raises(ValueError):
        _CALLS[name](math.nextafter(top, math.inf))
    with pytest.raises(ValueError):
        _CALLS[name](1.2 * top)


def test_doc_states_main_override_domains():
    text = " ".join(DOC.read_text(encoding="utf-8").split())
    assert "f_wt, f_bt and flex-joint getters must be finite positive" not in text
    assert "f_bt and the von Mises design factor a finite real scalar in (0, 1]" in text
    assert "flex-joint angle a finite real scalar in (0, 90] deg" in text


def test_doc_lists_five_tables_and_eight_getters():
    text = DOC.read_text(encoding="utf-8")
    assert "three public reference tables" not in text
    for table in ("config_catalog", "standards_crosswalk", "material_sn_scf_dff",
                  "riser_stackup", "rig_riser_interface"):
        assert f"`{table}`" in text
    for name in ("get_riser_dff", "get_riser_scf", "get_tension_weight_factor",
                 "get_buoyancy_tension_factor", "get_von_mises_design_factor",
                 "get_flexjoint_angle_limit", "get_amjig_envelope_criteria",
                 "get_dnv_safety_class_factor"):
        assert f"{name}(" in text, name
