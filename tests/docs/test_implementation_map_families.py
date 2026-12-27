# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Inventory regressions for the supplemental engineering families.

Expected symbols are read independently from the named source definitions,
not discovered by the inventory generator. No solver or calculator is imported.
"""

import ast
import copy
import hashlib
import importlib.util
from pathlib import Path

import pytest
import yaml


ROOT = Path(__file__).resolve().parents[2]
SPEC = importlib.util.spec_from_file_location(
    "family_map_generator", ROOT / "scripts/generate_implementation_map.py"
)
GENERATOR = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(GENERATOR)

MEMBERS = {
    "second-order-slow-drift-response": (
        ("orcawave/drift_forces.py", "compute_mean_drift_force"),
        ("orcawave/drift_forces.py", "newman_approximation"),
        ("orcawave/drift_forces.py", "full_qtf_slowly_varying"),
        ("hydrodynamics/bemrosetta/models/qtf_data.py", "QTFComponent.get_mean_drift"),
    ),
    "extreme-statistics": (
        ("orcaflex/postprocessor.py", "fit_weibull"),
        ("orcaflex/postprocessor.py", "fit_gumbel"),
        ("hydrodynamics/river_currents/extremes.py", "WeibullFit.return_level"),
        ("hydrodynamics/river_currents/extremes.py", "GumbelFit.return_level"),
        ("subsea/pipeline/free_span/weibull_current.py", "fit_weibull_current"),
    ),
    "design-waves": (
        ("solvers/openfoam/wave_models.py", "RegularWaveBC.to_dict"),
        ("solvers/orcaflex/modular_generator/builders/environment_builder.py",
         "EnvironmentBuilder._build_wave_trains"),
        ("hydrodynamics/planing_hull/solver.py", "PlaningMotionSolver._wave_surface"),
    ),
    "sloshing": (
        ("hydrodynamics/sloshing.py", "rectangular_tank_periods"),
        ("hydrodynamics/sloshing.py", "cylindrical_tank_periods"),
        ("hydrodynamics/sloshing.py", "screen_tank"),
        ("hydrodynamics/sloshing.py", "router"),
    ),
    "geotechnics": (
        ("geotechnical/piles.py", "skin_friction_clay"),
        ("geotechnical/pile_capacity.py", "alpha_method_capacity"),
        ("geotechnical/anchors.py", "suction_anchor_capacity"),
        ("geotechnical/mudmat.py", "mudmat_bearing_capacity"),
        ("geotechnical/liquefaction.py", "assess_liquefaction"),
    ),
    "pipelay-screening": (
        ("pipelay/workflow.py", "router"),
        ("pipelay/workflow.py", "run_jlay"),
        ("pipelay/workflow.py", "run_reel_lay"),
        ("pipelay/workflow.py", "_reel_result"),
        ("pipelay/workflow.py", "_operability"),
        ("orcaflex/pipelay_analysis.py", "JLayConfig.calculate_sagbend"),
        ("orcaflex/pipelay_analysis.py", "LayOperability.generate_operability_table"),
        ("orcaflex/pipelay_analysis.py", "LayOperability.lay_rate_at_hs"),
        ("orcaflex/pipelay_analysis.py", "calculate_stinger_radius"),
    ),
    "scour": (
        ("geotechnical/scour.py", "critical_sediment_motion"),
        ("geotechnical/scour.py", "pipeline_scour_depth"),
        ("geotechnical/scour.py", "monopile_scour_depth"),
        ("geotechnical/scour.py", "monopile_scour_depth_hec18"),
        ("geotechnical/scour.py", "rock_armour_thickness"),
        ("geotechnical/cfg_workflows.py", "ScourWorkflow.router"),
    ),
    "riser-database-tables-and-lookups": (
        ("riser_database/loader.py", "_load_table"),
        ("riser_database/loader.py", "RiserDatabase.load"),
        ("scripts/riser_database/build_tables.py", "_riser_input_row"),
        ("scripts/riser_database/build_tables.py", "_pipe_row"),
        ("riser_database/getters.py", "get_riser_dff"),
        ("riser_database/getters.py", "get_riser_scf"),
        ("riser_database/getters.py", "get_tension_weight_factor"),
        ("riser_database/getters.py", "get_buoyancy_tension_factor"),
        ("riser_database/getters.py", "get_von_mises_design_factor"),
        ("riser_database/getters.py", "get_flexjoint_angle_limit"),
        ("riser_database/code_check_getters.py", "get_dnv_safety_class_factor"),
        ("riser_database/getters.py", "get_amjig_envelope_criteria"),
    ),
}


def _full(path):
    """Members outside the package are given from the repository root."""
    return path if path.startswith("scripts/") else "src/digitalmodel/" + path


@pytest.fixture(scope="module")
def document():
    return yaml.safe_load((ROOT / "docs/registry/implementation-map.yaml").read_text())


@pytest.fixture(scope="module")
def sources():
    """Parse each source file of this checkout once for the module."""
    return GENERATOR.Sources(ROOT)


@pytest.mark.parametrize("family_id", MEMBERS)
def test_supplemental_family_is_required(document, sources, family_id):
    doc = copy.deepcopy(document)
    doc["families"] = [f for f in doc["families"] if f["id"] != family_id]
    assert f"missing or empty family: {family_id}" in GENERATOR.check_map(doc, ROOT, sources)


@pytest.mark.parametrize("family_id,path,symbol", [
    (family, path, symbol)
    for family, members in MEMBERS.items() for path, symbol in members
])
def test_reviewed_member_is_mapped(document, family_id, path, symbol):
    family = next(f for f in document["families"] if f["id"] == family_id)
    assert any(e["path"] == _full(path) and e["symbol"] == symbol
               for e in family["implementations"])


@pytest.mark.parametrize("family_id", MEMBERS)
def test_supplement_has_current_evidence_and_bounded_claims(document, family_id):
    family = next(f for f in document["families"] if f["id"] == family_id)
    assert family["coverage"] == "partial"
    assert family["inventory_scope"]["revision"]
    assert family["inventory_scope"]["method_note"] == (
        "docs/registry/implementation-map-families.md"
    )
    assert family["limitations"]
    identities = [(e["path"], e["symbol"]) for e in family["implementations"]]
    assert len(identities) == len(set(identities))
    for entry in family["implementations"]:
        source = (ROOT / entry["path"]).read_bytes()
        node = GENERATOR.definitions(source.decode())[entry["symbol"]]
        assert entry["line"] == GENERATOR.start_line(node)
        assert entry["file_sha256"] == hashlib.sha256(source).hexdigest()
        assert entry["body_sha256"] == GENERATOR.body_digest(node)
        assert entry["what"] and entry["relation"]


def test_scour_lookup_worked_example(document):
    """Hand count from scour.py and cfg_workflows.py: six calculations
    plus one configuration delegate gives seven callable members. Result
    records are data models and do not add independent calculations.
    """
    family = next(f for f in document["families"] if f["id"] == "scour")
    calculations = {e["symbol"] for e in family["implementations"]
                    if e["relation"] == "independent"}
    delegates = {e["symbol"] for e in family["implementations"]
                 if e["relation"] == "delegate"}
    assert calculations == {
        "critical_sediment_motion", "pipeline_scour_depth",
        "monopile_scour_depth", "monopile_scour_depth_hec18", "rock_armour_thickness",
        "post_scour_vertical_stress_kpa",
    }
    assert delegates == {"ScourWorkflow.router"}


def test_pipelay_screening_delegation(document, sources):
    """Trace the two analytical branches of router, excluding the S-lay solver."""
    families = {f["id"]: f for f in document["families"]}
    rows = {e["symbol"]: e for e in families["pipelay-screening"]["implementations"]}
    expected = {
        "router": {"run_jlay", "run_reel_lay", "calculate_stinger_radius"},
        "run_jlay": {"JLayConfig.calculate_sagbend", "_operability"},
        "run_reel_lay": {"_reel_result", "_operability"},
        "_operability": {"LayOperability.generate_operability_table"},
        "LayOperability.generate_operability_table": {"LayOperability.lay_rate_at_hs"},
    }
    for symbol, row in rows.items():
        targets = expected.get(symbol, set())
        assert row["relation"] == ("delegate" if targets else "independent")
        assert {(d["path"], d["symbol"]) for d in row.get("delegates_to", [])} == {
            (rows[name]["path"], name) for name in targets
        }
        node = sources.index(row["path"])[symbol]
        calls = {ast.unparse(call.func).split(".")[-1] for call in ast.walk(node)
                 if isinstance(call, ast.Call)}
        assert {name.split(".")[-1] for name in targets} <= calls

    tension = families["effective-tension-riser-stack-up"]["implementations"]
    jlay = next(e for e in tension if e["symbol"] == "run_jlay")
    assert jlay["relation"] == "caller"
    assert jlay["delegates_to"] == [dict(
        path=rows["JLayConfig.calculate_sagbend"]["path"], symbol="JLayConfig.calculate_sagbend"
    )]


@pytest.mark.parametrize(
    "family_id", ["scour", "pipelay-screening", "riser-database-tables-and-lookups"])
def test_scoped_reconciliation_matches_live_source(document, family_id):
    """Candidate rows and counts are derived together from the bounded sources."""
    family = copy.deepcopy(next(f for f in document["families"] if f["id"] == family_id))
    original = copy.deepcopy(family)
    candidates = [r for r in document["rejected_candidates"] if family_id in r["families"]]
    scoped = {"families": [family], "rejected_candidates": copy.deepcopy(candidates)}
    texts = {p: (ROOT / p).read_text() for p in family["inventory_scope"]["source_paths"]}
    GENERATOR.reconcile(scoped, texts, GENERATOR.Sources(ROOT))
    assert family["reconciliation"] == original["reconciliation"]
    assert family["search_audit"] == original["search_audit"]
    assert scoped["rejected_candidates"] == candidates


def test_riser_database_rows_are_classified(document):
    """#6725: every package method family has a row; the old candidate is resolved.

    The buoyancy factor is an API RP 16Q tension-factor lookup, not an on-bottom
    stability calculation, so its DNV-RP-E305 name match is rejected with a reason.
    """
    family = next(f for f in document["families"]
                  if f["id"] == "riser-database-tables-and-lookups")
    prefix = "src/digitalmodel/riser_database/"
    assert {e["path"] for e in family["implementations"]} == {
        prefix + "loader.py", prefix + "getters.py", prefix + "code_check_getters.py",
        "scripts/riser_database/build_tables.py"}
    load = next(e for e in family["implementations"] if e["symbol"] == "RiserDatabase.load")
    assert load["relation"] == "delegate"
    assert load["delegates_to"] == [{"path": prefix + "loader.py", "symbol": "_load_table"}]
    rows = [r for r in document["rejected_candidates"]
            if r["path"] == prefix + "getters.py"
            and r.get("symbol") == "get_buoyancy_tension_factor"]
    assert len(rows) == 1
    assert rows[0]["families"] == ["dnv-rp-e305-on-bottom-stability"]
    assert "disposition" not in rows[0] and "API RP 16Q" in rows[0]["reason"]


def test_related_defects_have_inspection_evidence(document):
    by_issue = {row["issue"]: row for row in document["other_defects"]}
    for number in (2617, 2618):
        assert by_issue[number]["status"] == "not_checked"
        assert by_issue[number]["evidence"]
        assert by_issue[number]["what"]


def test_scoped_reconciliation_does_not_expand_inventory(tmp_path):
    """Only one of two hand-written matching definitions is in scope.

    The reviewed file has one unresolved name; the other file must not
    contribute either a search hit or an unresolved candidate.
    """
    texts = {"reviewed.py": "def scour_depth(): pass\n",
             "unreviewed.py": "def scour_depth(): pass\n"}
    for path, text in texts.items():
        (tmp_path / path).write_text(text)
    family = {
        "id": "scour", "implementations": [],
        "inventory_scope": {"source_paths": ["reviewed.py"]},
        "search_signals": [{"search": "algorithm", "pattern": "scour"}],
    }
    doc = {"families": [family], "rejected_candidates": []}
    GENERATOR.reconcile(doc, texts, GENERATOR.Sources(tmp_path))
    assert family["search_audit"] == [{"search": "algorithm", "matching_files": 1}]
    assert family["reconciliation"] == {
        "matched_definitions": 1, "unresolved_definitions": 1,
    }
    assert [row["path"] for row in doc["rejected_candidates"]] == ["reviewed.py"]


def test_reconciled_scoped_names_still_have_partial_coverage(tmp_path):
    """Accounting for a known name cannot prove coverage beyond its file."""
    (tmp_path / "reviewed.py").write_text("def scour_depth(): pass\n")
    family = {
        "id": "scour", "implementations": [
            {"path": "reviewed.py", "symbol": "scour_depth"}],
        "inventory_scope": {"source_paths": ["reviewed.py"]},
        "search_signals": [{"search": "algorithm", "pattern": "scour"}],
    }
    doc = {"families": [family], "rejected_candidates": []}
    GENERATOR.reconcile(doc, {"reviewed.py": "def scour_depth(): pass\n"},
                        GENERATOR.Sources(tmp_path))
    assert family["reconciliation"]["unresolved_definitions"] == 0
    assert family["coverage"] == "partial"


def test_regeneration_refreshes_scope_revision_without_mutating_input(tmp_path):
    """A regenerated supplement describes the new revision, retaining its files."""
    (tmp_path / "reviewed.py").write_text("def scour_depth(): pass\n")
    family = {
        "id": "scour", "implementations": [
            {"path": "reviewed.py", "symbol": "scour_depth", "line": 1}],
        "inventory_scope": {"source_paths": ["reviewed.py"], "revision": "a" * 40},
        "search_signals": [{"search": "algorithm", "pattern": "scour"}],
    }
    doc = {"families": [family], "rejected_candidates": [], "searched": {},
           "seed_verification": []}
    refreshed = GENERATOR.regenerate(doc, tmp_path, tracked_paths=["reviewed.py"],
                                     revision="b" * 40)
    scope = refreshed["families"][0]["inventory_scope"]
    assert scope == {"source_paths": ["reviewed.py"], "revision": "b" * 40}
    assert family["inventory_scope"]["revision"] == "a" * 40
    assert refreshed["families"][0]["coverage"] == "partial"


def test_published_inventory_total_matches_family_rows(document):
    """The stated total equals the sum of the family table and the YAML members."""
    import re
    text = (ROOT / "docs/registry/implementation-map-families.md").read_text()
    rows = dict(re.findall(r"^\| `([a-z0-9-]+)` \| (\d+) \|", text, flags=re.M))
    assert set(rows) == set(MEMBERS)
    counts = {f["id"]: len(f["implementations"]) for f in document["families"] if f["id"] in rows}
    assert {k: int(v) for k, v in rows.items()} == counts
    stated = int(re.search(r"The inventory holds (\d+) members\.", text).group(1))
    assert stated == sum(counts.values()) == 82


def test_implementation_map_entry_total_matches_yaml(document):
    """The map page's family and entry totals equal the YAML (issue 8584 round 2)."""
    import re
    text = (ROOT / "docs/registry/implementation-map.md").read_text()
    match = re.search(r"The map now contains (\d+) families and ([\d,]+) entries", text)
    assert match, "entry-total sentence missing from implementation-map.md"
    families = document["families"]
    entries = sum(len(f.get("implementations") or []) for f in families)
    assert int(match.group(1)) == len(families)
    assert int(match.group(2).replace(",", "")) == entries
