"""Portfolio presentation must preserve calculation evidence and honest review state."""
import copy
import importlib.util
import hashlib
import json
import re
import shutil
import subprocess
from pathlib import Path
from types import ModuleType

import pytest

from digitalmodel.reporting.provenance import Provenance
from digitalmodel.reporting.engine import render_html
from digitalmodel.reporting.spec import (
    DocumentMeta, FigureBlock, ReportSpec, RevisionRow, Section, StatusBlock, TableBlock,
)

PUBLIC = {"data_basis": "synthetic", "results": {"status": {"result": "FAIL"}}}
MODULE = Path(__file__).resolve().parents[2] / "scripts/reporting/cp_review_document.py"


def api() -> ModuleType:
    spec = importlib.util.spec_from_file_location("cp_review_document", MODULE)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def source() -> ReportSpec:
    return ReportSpec(
        document=DocumentMeta(
            number="X0000-CP-001-00", revision="00", title="Jacket regression",
            project="CP module", client="Internal", checked_by="Pending",
            approved_by="Pending", revision_history=[RevisionRow(
                rev="00", description="Worked example for public reading", checked="Pending",
                approved="Pending",
            )],
        ),
        sections=[Section(key="demand", title="Current demand", blocks=[TableBlock(
            title="Demand", columns=["Zone", "Current"], units=["-", "A"],
            rows=[["Submerged", 66.499]],
        )])],
        provenance=Provenance(code_edition="test", units_system="SI", validated_path="screening").add("file", "input.yml", digest="sha256:abc"),
    )


def test_render_retains_evidence_and_ten_sections_without_mutating_source() -> None:
    module = api()
    spec = source()
    before = spec.model_dump()
    html = module.render_review(spec, "S01", **PUBLIC)
    assert spec.model_dump() == before
    assert "66.499" in html and 'id="demand"' in html
    for title in module.SECTION_TITLES:
        assert title in html
    assert "deferred by the owner" in html
    assert "No engineering acceptance" in html
    assert '<script src=' not in html
    assert 'id="cp-review-ui"' in html
    config_match = re.search(
        r'<script id="cp-review-config" type="application/json">(.*?)</script>', html,
    )
    assert config_match is not None
    config = json.loads(config_match.group(1))
    core = re.sub(r'<!--CP_REVIEW_START-->[\s\S]*?<!--CP_REVIEW_END-->', '', html)
    assert hashlib.sha256(core.encode()).hexdigest() == config["content_sha256"]


def test_comment_seed_binds_exact_document_and_pending_review() -> None:
    module = api()
    html = module.render_review(source(), "S01", **PUBLIC)
    seed = module.comment_seed(html, "S01", "00")
    module.validate_comments(html, seed)
    assert seed["reviewer_assignment"] == "pending"
    assert all(row["decision"] == "pending" for row in seed["results"])
    assert seed["comments"] == []
    with pytest.raises(ValueError, match="digest"):
        module.validate_comments(html + " ", seed)


@pytest.mark.parametrize("field,value", [("report_id", "S02"), ("revision", "01")])
def test_wrong_report_or_revision_cannot_be_loaded(field: str, value: str) -> None:
    module = api()
    html = module.render_review(source(), "S01", **PUBLIC)
    seed = module.comment_seed(html, "S01", "00")
    seed[field] = value
    with pytest.raises(ValueError):
        module.validate_comments(html, seed)


def test_malformed_comments_and_issued_metadata_fail_closed() -> None:
    module = api()
    html = module.render_review(source(), "S01", **PUBLIC)
    seed = module.comment_seed(html, "S01", "00")
    bad = copy.deepcopy(seed)
    bad["results"][0]["decision"] = "APPROVED"
    with pytest.raises(ValueError):
        module.validate_comments(html, bad)
    bad = copy.deepcopy(seed)
    bad["comments"] = [{"id": "c1", "section": "review-1", "quote": "Evidence",
                        "reviewer": "Reviewer", "text": "Check", "disposition": "deferred"}]
    with pytest.raises(ValueError):
        module.validate_comments(html, bad)
    spec = source()
    spec.document.revision_history[0].description = "Issued"
    with pytest.raises(ValueError, match="worked example"):
        module.render_review(spec, "S01", **PUBLIC)


def test_embedded_json_cannot_close_script() -> None:
    module = api()
    with pytest.raises(ValueError):
        module.render_review(source(), '</script><script>alert(1)</script>', **PUBLIC)


def test_summary_and_findings_include_actual_governing_result() -> None:
    spec = source()
    spec.sections[0].blocks.append(StatusBlock(
        label="Output", status="FAIL", governing_case="final",
        detail="55 anodes supply 66.499 A against 208 A demand",
    ))
    rendered = api().render_review(spec, "S01", **PUBLIC)
    assert rendered.count("55 anodes supply 66.499 A against 208 A demand") == 4
    assert "Governing case: final" in rendered
    assert 'id="result-demand-1"' in rendered
    seed = api().comment_seed(rendered, "S01", "00")
    assert {"id": "result-demand-1", "decision": "pending"} in seed["results"]


def test_numeric_tables_and_plot_payloads_are_preserved() -> None:
    spec = source()
    spec.sections[0].blocks.append(FigureBlock(
        title="Demand", figure_id="demand-curve", caption="Regression curve",
        plotly={"data": [{"x": [0, 25], "y": [10, 160], "type": "scatter"}],
                "layout": {"title": "Demand"}},
    ))
    before, after = render_html(spec), api().render_review(spec, "S01", **PUBLIC)
    tables = re.findall(r'<table>.*?</table>', before, re.S)
    assert any("66.499" in table for table in tables)
    assert all(table in after for table in tables)
    pattern = r'<script[^>]*>(.*?)</script>'
    def plots(text: str) -> list[str]:
        return [s for s in re.findall(pattern, text, re.S)
                if "Plotly.newPlot(" in s and len(s) < 100000]
    assert plots(before) == plots(after)
    assert plots(before), "Must exercise a real plot payload"


UI_HARNESS = '''
const fs=require('fs'),vm=require('vm'),assert=require('assert');
const elements={};
const get=id=>elements[id]||(elements[id]={value:'',textContent:'',files:[],appendChild(){}});
get('cp-review-config').textContent=JSON.stringify({report_id:'S01',revision:'00',
 content_sha256:require('crypto').createHash('sha256').update('exact HTML').digest('hex'),
 sections:[{id:'review-1',title:'Executive Summary'}]});
global.document={getElementById:get,createElement:()=>({click(){}})};
global.crypto=require('crypto').webcrypto;
Object.defineProperty(global,'navigator',{value:{clipboard:{writeText:async()=>{global.copied=true;}}}});
vm.runInThisContext(fs.readFileSync(process.argv[2],'utf8'));
(async()=>{
 await get('cp-copy').onclick(); assert(!global.copied);
 const data=Buffer.from('exact HTML');
 get('cp-html').files=[{arrayBuffer:async()=>data}];await get('cp-html').onchange();
 const state={schema_version:1,report_id:'S01',revision:'00',
 report_sha256:require('crypto').createHash('sha256').update(data).digest('hex'),
 standard_revision:'c955b86159acc4f9e9f5964690c24dd1411e5b48',
 results:[{id:'review-1',decision:'pending'}],comments:[],prior_rounds:[],decision_conflicts:[]};
 get('cp-load').files=[{size:100,text:async()=>JSON.stringify(state)}];
 await get('cp-load').onchange();await get('cp-copy').onclick();assert(global.copied);
 get('cp-reviewer').value='Reviewer';get('cp-comment').value='Check output';
 get('cp-section').value='review-1';get('cp-decision').value='revise';
 get('cp-disposition').value='deferred';get('cp-add').onclick();
 assert(!JSON.parse(get('cp-preview').textContent).comments.length);
 get('cp-reason').value='Independent check needed';get('cp-add').onclick();
 const comment=JSON.parse(get('cp-preview').textContent).comments[0];
 assert(comment.id&&comment.disposition==='deferred'&&comment.reason);
 global.copied=false;await get('cp-copy').onclick();assert(!global.copied);
 const incoming={...state,results:[{id:'review-1',decision:'accept'}]};
 get('cp-load').files=[{size:100,text:async()=>JSON.stringify(incoming)}];
 await get('cp-load').onchange();await get('cp-load').onchange();
 const merged=JSON.parse(get('cp-preview').textContent);
 assert.equal(merged.comments.length,1);assert.equal(merged.decision_conflicts.length,1);
 assert(merged.prior_rounds.every(round=>round.prior_rounds.length===0));
 get('cp-html').files=[{arrayBuffer:async()=>data}];await get('cp-html').onchange();
 let saved='';global.window={showSaveFilePicker:async()=>({
 createWritable:async()=>({write:async value=>{saved=value;},close:async()=>{}}),
 getFile:async()=>({text:async()=>saved})})};
 await get('cp-save').onclick();assert.equal(JSON.parse(saved).comments.length,1);
 assert(get('cp-message').textContent.includes('read back successfully'));
 // A pending round must remain pending when a later round accepts it.
 const snapshotSeed={...state,report_id:'S01',results:[{id:'review-1',decision:'pending'}],
 comments:[],prior_rounds:[],decision_conflicts:[]};
 // Reload a new UI instance to isolate the initial pending round.
 vm.runInThisContext(fs.readFileSync(process.argv[2],'utf8'));
 get('cp-html').files=[{arrayBuffer:async()=>data}];await get('cp-html').onchange();
 get('cp-load').files=[{size:100,text:async()=>JSON.stringify(snapshotSeed)}];
 await get('cp-load').onchange();
 const accepted={...snapshotSeed,results:[{id:'review-1',decision:'accept'}]};
 get('cp-load').files=[{size:100,text:async()=>JSON.stringify(accepted)}];
 await get('cp-load').onchange();
 const firstMerge=JSON.parse(get('cp-preview').textContent);
 assert.equal(firstMerge.results[0].decision,'accept');
 assert.equal(firstMerge.prior_rounds[0].results[0].decision,'pending');
 assert.equal(firstMerge.prior_rounds[0].decision_conflicts.length,0);
 const archived=JSON.stringify(firstMerge.prior_rounds);
 get('cp-comment').value='A later conflicting review';get('cp-decision').value='reject';
 get('cp-add').onclick();
 const edited=JSON.parse(get('cp-preview').textContent);
 assert.equal(edited.decision_conflicts.length,1);
 assert.equal(JSON.stringify(edited.prior_rounds),archived);
 const rejected={...snapshotSeed,results:[{id:'review-1',decision:'reject'}]};
 get('cp-load').files=[{size:100,text:async()=>JSON.stringify(rejected)}];
 await get('cp-load').onchange();
 const nextMerge=JSON.parse(get('cp-preview').textContent);
 assert.equal(JSON.stringify(nextMerge.prior_rounds.slice(0,firstMerge.prior_rounds.length)),archived);
 // Restore the earlier harness state for its saved-file reload checks.
 vm.runInThisContext(fs.readFileSync(process.argv[2],'utf8'));
 get('cp-html').files=[{arrayBuffer:async()=>data}];await get('cp-html').onchange();
 get('cp-load').files=[{size:saved.length,text:async()=>saved}];
 await get('cp-load').onchange();
 // Reload into a live session as well, retaining the original merge/de-duplication check.
 await get('cp-load').onchange();
 assert.equal(JSON.parse(get('cp-preview').textContent).comments.length,1);
 get('cp-html').files=[{arrayBuffer:async()=>Buffer.from('edited HTML')}];
 await get('cp-html').onchange();await get('cp-copy').onclick();assert(!global.copied);
})().catch(e=>{console.error(e);process.exit(1)});
'''


def test_offline_ui_rejects_unbound_and_reused_exports(tmp_path: Path) -> None:
    node = shutil.which("node")
    if not node:
        pytest.skip("Node is required for offline UI unit execution")
    script = MODULE.with_name("cp_review_ui.js")
    harness = tmp_path / "check.cjs"
    harness.write_text(UI_HARNESS, encoding="utf-8")
    result = subprocess.run([node, str(harness), str(script)], capture_output=True,
                            text=True, creationflags=getattr(subprocess, "CREATE_NO_WINDOW", 0))
    assert result.returncode == 0, result.stderr


# --- Issue 3277: public worked-example wording -------------------------------

USE_STATUS = ("Use status: approved for client use subject to an engineer-of-record "
              "check of this deliverable.")


def public_source() -> ReportSpec:
    spec = source()
    spec.document.client = "None: worked example, not client work"
    spec.document.revision_history[0].description = "Worked example for public reading"
    spec.sections[0].blocks.append(StatusBlock(
        label="Anode design adequacy", status="FAIL", governing_case="final",
        detail="25 x 150 kg anodes fail the final current output check; " + USE_STATUS,
    ))
    return spec


FAIL_RESULTS = {"status": {"result": "FAIL", "governing_case": "final"},
                "current_output_verification": {
                    "adequate": False, "anode_count": 25, "anode_count_source": "mass",
                    "count_by_mass": 25, "count_by_initial_current": 3, "count_by_final_current": 40,
                    "recommended_anode_count": 40}}


def visible_text(html: str) -> str:
    html = re.sub(r"<script.*?</script>", "", html, flags=re.S)
    return re.sub(r"<[^>]+>", " ", html)


def test_public_wording_labels_worked_example_without_internal_or_client_use() -> None:
    spec = public_source()
    text = visible_text(api().render_review(spec, "S02", data_basis="synthetic",
                                            results=FAIL_RESULTS))
    assert "Worked example on synthetic data, not client work." in text
    for phrase in ("Internal review draft", "client use", "client issue", "EOR",
                   "engineer-of-record", "review draft"):
        assert phrase not in text, phrase
    assert "25 x 150 kg anodes fail the final current output check" in text
    assert "No engineering acceptance" in text
    assert spec.sections[0].blocks[-1].detail.endswith(USE_STATUS)


def test_fail_recommendation_uses_the_calculated_counts() -> None:
    text = visible_text(api().render_review(public_source(), "S02", data_basis="synthetic",
                                            results=FAIL_RESULTS))
    assert ("Use at least 40 anodes instead of 25 (15 more). The final "
            "current-output check sets this count, not the anode mass.") in text


def test_pass_needs_no_design_change_and_unknown_fail_is_not_established() -> None:
    passed = {"status": {"result": "PASS"}}
    text = visible_text(api().render_review(source(), "S06", data_basis="synthetic",
                                            results=passed))
    assert "No design change is needed for this worked example." in text
    text = visible_text(api().render_review(public_source(), "S07", data_basis="synthetic",
                                            results={"status": {"result": "FAIL"}}))
    assert "A case-specific design change is not established" in text


@pytest.mark.parametrize("results", [
    {}, {"status": {}}, {"status": {"result": None}}, {"status": {"result": float("nan")}},
    {"status": {"result": "NOT_EVALUATED"}}, {"status": {"result": "ASSESSMENT"}},
    {"status": {"result": "fail"}}, {"status": {"result": "pass"}},
])
def test_missing_or_unknown_verdict_is_never_read_as_a_pass(results: dict) -> None:
    text = visible_text(api().render_review(public_source(), "S02", data_basis="synthetic",
                                            results=results))
    assert "No design change is needed" not in text
    assert "Design adequacy is not established" in text


def _flat_fail(**counts: object) -> dict:
    check = {"adequate": False, "anode_count": 25, "count_by_mass": 25,
             "count_by_initial_current": 3, "count_by_final_current": 40,
             "recommended_anode_count": 40}
    check.update(counts)
    return {"status": {"result": "FAIL"}, "current_output_verification": check}


def test_initial_or_mass_governed_fail_names_the_count_and_its_check() -> None:
    rec = api()._recommendation
    initial = rec(_flat_fail(count_by_initial_current=45, recommended_anode_count=45))
    assert initial.startswith("Use at least 45 anodes instead of 25 (20 more). The "
                              "initial current-output check sets this count, not the "
                              "anode mass.")
    both = rec(_flat_fail(count_by_initial_current=40))
    assert "The initial and final current-output checks set this count" in both
    mass = rec(_flat_fail(count_by_mass=60, count_by_final_current=30,
                          recommended_anode_count=60))
    assert mass.startswith("Use at least 60 anodes instead of 25 (35 more). The "
                           "anode-mass check sets this count")
    assert "Longer anodes" not in mass


def test_numpy_integer_counts_are_counts_and_nan_or_bool_are_not() -> None:
    import numpy as np
    rec = api()._recommendation
    text = rec(_flat_fail(anode_count=np.int32(25), count_by_final_current=np.int64(40),
                          recommended_anode_count=np.int32(40)))
    assert text.startswith("Use at least 40 anodes instead of 25 (15 more).")
    for bad in (float("nan"), 40.0, None, True, "40"):
        assert "not established" in rec(_flat_fail(recommended_anode_count=bad)), bad


CASES_DIR = Path(__file__).resolve().parents[2] / "docs/domains/cathodic_protection/reports/cases"


def _committed(case_id: str) -> dict:
    return json.loads((CASES_DIR / case_id / "results.json").read_text("utf-8"))


def test_family_fail_names_the_governing_check_and_no_count_that_still_fails() -> None:
    # S08 with lower_bracelet 16 still fails: 0.3 x 16 x 20 kg = 96 kg < 240.9 kg.
    s08 = api()._recommendation(_committed("S08"))
    assert s08.startswith("The governing check is: bottom_assembly:lower_bracelet:mass "
                          "governs at adequacy ratio 4.015 (governing case mass, "
                          "governing component bottom_assembly).")
    # S09 is governed by the operation-phase output of the sea family (20 A demand).
    s09 = api()._recommendation(_committed("S09"))
    assert s09.startswith("The governing check is: one or more phase output checks fail "
                          "(governing case phase_output). Failing life-phase checks: "
                          "operation phase, sea family (final output and initial output "
                          "fail).")
    for text in (s08, s09):
        assert "instead of" not in text
        assert "do not show that every check passes" in text
        assert "design change is not established" not in text
    text = visible_text(api().render_review(public_source(), "S08", data_basis="synthetic",
                                            results=_committed("S08")))
    assert "Recommendation: The governing check is: bottom_assembly" in text


def test_family_fail_without_a_named_check_or_phases_says_so() -> None:
    import numpy as np
    results = _committed("S09")
    results["status"] = {"result": "FAIL", "reason": float("nan"), "governing_case": None}
    sea = results["riser_base_assessment"]["phases"][1]["families"]["sea"]
    sea["output_checks"] = {}
    sea["additional_anode_count"] = np.int32(2)
    text = api()._recommendation(results)
    assert text.startswith("The calculation records name no governing check. Failing "
                           "life-phase checks: operation phase, sea family.")
    sea["additional_anode_count"] = True
    results["riser_base_assessment"]["phases"].append(None)
    assert "Failing life-phase" not in api()._recommendation(results)
    del results["riser_base_assessment"]
    assert "Failing life-phase" not in api()._recommendation(results)


def test_data_basis_and_revision_label_are_required() -> None:
    with pytest.raises(ValueError, match="data basis"):
        api().render_review(public_source(), "S02", data_basis="client", results=FAIL_RESULTS)
    spec = public_source()
    spec.document.revision_history[0].description = "Issued"
    with pytest.raises(ValueError, match="worked example"):
        api().render_review(spec, "S02", data_basis="synthetic", results=FAIL_RESULTS)


@pytest.mark.parametrize("changes", [
    {"anode_count": -1}, {"anode_count": 0}, {"count_by_initial_current": 45},
    {"count_by_mass": -1}, {"count_by_mass": True}, {"count_by_mass": float("nan")},
    {"count_by_mass": None}, {"families": []},
])
def test_no_count_from_invalid_or_contradictory_sizing_records(changes: dict) -> None:
    text = api()._recommendation(_flat_fail(**changes))
    assert "not established" in text and "Use at least" not in text


def test_missing_sizing_case_cannot_establish_a_governing_count() -> None:
    results = _flat_fail()
    del results["current_output_verification"]["count_by_initial_current"]
    assert "not established" in api()._recommendation(results)


def test_geometry_warning_limits_the_count_to_the_calculation() -> None:
    # S02. A solid fresh cylinder holds pi * 0.06² * 0.9 * 2750 = 27.99 kg, below 150 kg.
    text = api()._recommendation(_flat_fail(final_geometry_warning="inconsistent net mass"))
    assert "40 anodes" in text and "15 more" in text
    assert "Use at least" not in text and "Longer anodes" not in text
    assert "geometry" in text and "mass" in text and "rerun" in text


def test_adapter_count_is_not_an_installation_instruction() -> None:
    spec = public_source()
    block = spec.sections[0].blocks[-1]
    block.detail = "N_final=40; install 40 anodes (B401 Sec. 7.8); " + USE_STATUS
    results = _flat_fail(final_geometry_warning="inconsistent net mass")
    page = api().render_review(spec, "S02", data_basis="synthetic", results=results)
    assert "install 40 anodes" not in visible_text(page)
    assert "N_final=40; calculated requirement of 40 anodes (B401 Sec. 7.8)" in page
    assert "install 40 anodes" in block.detail


@pytest.mark.parametrize("value", [None, float("nan"), True, "PASS", [], 0, -1, 10**100])
def test_malformed_status_and_phase_records_cannot_grant_approval(value: object) -> None:
    module = api()
    assert "not established" in module._recommendation({"status": value})
    results = _committed("S09")
    results["riser_base_assessment"] = value
    assert "phase_output" in module._recommendation(results)
    malformed = {"status": {"result": "PASS"}, "current_output_verification": value}
    assert "not established" in module._recommendation(malformed)


@pytest.mark.parametrize("verification", [
    {}, {"adequate": True, "final_meets_demand": False},
    {"result": "PASS", "checks": {"sea": {"mass": False}}},
])
def test_pass_requires_consistent_verification(verification: dict) -> None:
    results = {"status": {"result": "PASS"}, "current_output_verification": verification}
    assert "not established" in api()._recommendation(results)


def test_pass_does_not_override_failure_or_missing_output_check() -> None:
    module = api()
    passed = {"status": {"result": "PASS"}}
    page = module.render_review(public_source(), "S02", data_basis="synthetic", results=passed)
    assert "No design change" not in page and "not established" in page
    for results in (_committed("S05"), _flat_fail(), _committed("S09")):
        results["status"]["result"] = "PASS"
        text = module._recommendation(results)
        assert "No design change" not in text and "not established" in text


@pytest.mark.parametrize("restriction", [
    "without an independent check.", "pending an independent engineering validation.",
])
def test_public_wording_preserves_independent_review_restrictions(restriction: str) -> None:
    spec = public_source()
    spec.sections[0].blocks[-1].detail = "Use status: not for client use " + restriction
    text = visible_text(api().render_review(spec, "S07", **PUBLIC))
    assert "client use" not in text
    assert "not for design use " + restriction in text
