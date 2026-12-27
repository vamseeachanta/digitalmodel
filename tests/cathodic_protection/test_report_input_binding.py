"""The anode-design report's input-file digest must hold the inputs it shows (#2120).

Merged module defaults (keys the file does not set) stay allowed. The
assessment report never shows ``cfg['inputs']``, so it is not bound to them
(follow-up to #7380): each adapter that calls ``_provenance`` has a test here.
"""

from __future__ import annotations

import copy
import hashlib
import math
import warnings
from pathlib import Path
from typing import Any

import numpy as np
import pytest
import yaml  # type: ignore[import-untyped]

from digitalmodel.cathodic_protection.engine_adapter import run_cathodic_protection
from digitalmodel.cathodic_protection.cp_reporting import (
    ComplianceStatus,
    CPAssessmentReport,
)
from digitalmodel.cathodic_protection.report_adapters import (
    _provenance,
    anode_design_report,
    assessment_report,
)

INPUT = (
    Path(__file__).resolve().parents[1]
    / "fixtures" / "cathodic_protection" / "workflow_inputs" / "jacket.yml"
)


def _routed(path: Path) -> dict[str, Any]:
    cfg = yaml.safe_load(path.read_bytes())
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        out = run_cathodic_protection(cfg)
    out["_config_file_path"] = str(path)
    out["_config_dir_path"] = str(path.parent)
    return out


def _copy_input(tmp_path: Path) -> Path:
    path = tmp_path / "jacket.yml"
    path.write_bytes(INPUT.read_bytes())
    return path


def test_digest_is_of_the_bytes_that_hold_the_inputs(tmp_path: Path) -> None:
    path = _copy_input(tmp_path)
    spec = anode_design_report(_routed(path))
    source = spec.provenance.sources[0]
    assert (source.kind, source.identifier) == ("file", "jacket.yml")
    assert source.digest == "sha256:" + hashlib.sha256(path.read_bytes()).hexdigest()


def test_file_edited_after_the_run_is_refused(tmp_path: Path) -> None:
    path = _copy_input(tmp_path)
    cfg = _routed(path)
    raw = yaml.safe_load(path.read_bytes())
    raw["inputs"]["design_data"]["design_life"] = 99
    path.write_text(yaml.safe_dump(raw), encoding="utf-8")
    with pytest.raises(ValueError, match=r"inputs\.design_data\.design_life"):
        anode_design_report(cfg)


def test_inputs_edited_after_the_run_are_refused(tmp_path: Path) -> None:
    cfg = _routed(_copy_input(tmp_path))
    cfg["inputs"]["structure"]["zones"] = cfg["inputs"]["structure"]["zones"][:-1]
    with pytest.raises(ValueError, match=r"inputs\.structure\.zones"):
        anode_design_report(cfg)


def test_key_missing_from_cfg_inputs_is_refused(tmp_path: Path) -> None:
    cfg = _routed(_copy_input(tmp_path))
    del cfg["inputs"]["design_data"]
    with pytest.raises(ValueError, match=r"inputs\.design_data"):
        anode_design_report(cfg)


def test_file_without_inputs_section_is_refused(tmp_path: Path) -> None:
    path = _copy_input(tmp_path)
    cfg = _routed(path)
    path.write_text("basename: cathodic_protection\n", encoding="utf-8")
    with pytest.raises(ValueError, match="no inputs mapping"):
        anode_design_report(cfg)


def test_unparsable_file_is_refused(tmp_path: Path) -> None:
    path = _copy_input(tmp_path)
    cfg = _routed(path)
    path.write_text("inputs: [unclosed\n", encoding="utf-8")
    with pytest.raises(ValueError, match="cannot be parsed"):
        anode_design_report(cfg)


@pytest.mark.parametrize("value", [True, 25, "25.0", None, complex(25.0), np.int32(25)])
def test_scalar_of_another_type_is_refused(tmp_path: Path, value: Any) -> None:
    path = _copy_input(tmp_path)
    cfg = _routed(path)
    file_value = yaml.safe_load(path.read_bytes())["inputs"]["design_data"]["design_life"]
    assert type(file_value) is float and file_value == 25.0
    cfg["inputs"]["design_data"]["design_life"] = value
    with pytest.raises(ValueError, match=r"inputs\.design_data\.design_life"):
        anode_design_report(cfg)


def test_bool_in_file_does_not_match_int_in_inputs(tmp_path: Path) -> None:
    path = _copy_input(tmp_path)
    raw = yaml.safe_load(path.read_bytes())
    raw["inputs"]["flag_probe"] = True
    path.write_text(yaml.safe_dump(raw), encoding="utf-8")
    cfg = _routed(path)
    cfg["inputs"]["flag_probe"] = 1
    with pytest.raises(ValueError, match=r"inputs\.flag_probe"):
        anode_design_report(cfg)


def test_defaults_merged_by_the_engine_are_allowed(tmp_path: Path) -> None:
    cfg = _routed(_copy_input(tmp_path))
    cfg["inputs"]["environment"] = {
        **cfg["inputs"].get("environment", {}), "module_default_probe": 1}
    cfg["inputs"]["module_default_section"] = {"a": 1}
    assert anode_design_report(cfg).provenance.sources[0].kind == "file"


def test_nan_in_file_matches_nan_in_inputs(tmp_path: Path) -> None:
    path = _copy_input(tmp_path)
    raw = yaml.safe_load(path.read_bytes())
    raw["inputs"]["nan_probe"] = float("nan")
    path.write_text(yaml.safe_dump(raw), encoding="utf-8")
    cfg = _routed(path)
    assert math.isnan(cfg["inputs"]["nan_probe"])
    assert anode_design_report(cfg).provenance.sources[0].kind == "file"


def test_crlf_copy_of_the_input_is_accepted(tmp_path: Path) -> None:
    path = tmp_path / "jacket.yml"
    path.write_bytes(INPUT.read_bytes().replace(b"\r\n", b"\n").replace(b"\n", b"\r\n"))
    cfg = _routed(path)
    assert anode_design_report(copy.deepcopy(cfg)).provenance.sources[0].kind == "file"


def test_no_file_path_keeps_results_only_provenance() -> None:
    cfg = _routed(INPUT)
    del cfg["_config_file_path"]
    kinds = [s.kind for s in anode_design_report(cfg).provenance.sources]
    assert kinds == ["results"]


# --- each adapter that calls _provenance (follow-up to #7380) ---------------

REFERENCE = INPUT.parent / "reference_jacket_60m_members.yml"


def _assessment_block() -> dict[str, Any]:
    report = CPAssessmentReport(
        report_title="CP assessment", report_date="2026-12-26", system_id="PL-01",
        asset_description="export line", overall_status=ComplianceStatus.COMPLIANT,
    )
    return {"report": report.model_dump(mode="json")}


def _assessment_file(tmp_path: Path, extra: dict[str, Any]) -> Path:
    path = tmp_path / "assess.yml"
    doc = {"basename": "cathodic_protection", "assessment": _assessment_block(),
           "report": {"kind": "assessment"}, **extra}
    path.write_text(yaml.safe_dump(doc), encoding="utf-8")
    return path


def _assessment_cfg(path: Path, **extra: Any) -> dict[str, Any]:
    return {"assessment": _assessment_block(), "_config_file_path": str(path),
            "_config_dir_path": str(path.parent), **extra}


def test_assessment_file_without_inputs_still_gets_its_file_source(tmp_path: Path) -> None:
    path = _assessment_file(tmp_path, {})
    spec = assessment_report(_assessment_cfg(path))
    kinds = [s.kind for s in spec.provenance.sources]
    assert kinds == ["file", "results"]
    file_source = spec.provenance.sources[0]
    assert file_source.identifier == "assess.yml"
    assert file_source.digest == "sha256:" + hashlib.sha256(path.read_bytes()).hexdigest()


def test_assessment_with_merged_default_inputs_gets_its_file_source(tmp_path: Path) -> None:
    path = _assessment_file(tmp_path, {})
    cfg = _assessment_cfg(path, inputs={"calculation_type": "module_default_probe"})
    assert [s.kind for s in assessment_report(cfg).provenance.sources] == ["file", "results"]


def test_assessment_file_with_inputs_and_cfg_without_is_not_bound(tmp_path: Path) -> None:
    path = _assessment_file(tmp_path, {"inputs": {"a": 1}})
    assert [s.kind for s in assessment_report(_assessment_cfg(path)).provenance.sources] == [
        "file", "results"]


def test_reference_analysis_report_still_binds_the_file(tmp_path: Path) -> None:
    path = tmp_path / REFERENCE.name
    path.write_bytes(REFERENCE.read_bytes())
    cfg = _routed(path)
    assert cfg["report"]["presentation"] == "reference_analysis"
    raw = yaml.safe_load(path.read_bytes())
    raw["inputs"]["design_data"]["design_life"] = 99
    path.write_text(yaml.safe_dump(raw), encoding="utf-8")
    with pytest.raises(ValueError, match=r"inputs\.design_data\.design_life"):
        anode_design_report(cfg)


@pytest.mark.parametrize("flag", [np.True_, np.False_, 1, 0, None, "True",
                                  np.timedelta64(1), float("nan"), complex(1)])
def test_bind_inputs_must_be_a_python_bool(flag: Any) -> None:
    with pytest.raises(TypeError, match="bind_inputs must be True or False"):
        _provenance({}, {}, "results", bind_inputs=flag)


def test_bind_inputs_has_no_default() -> None:
    with pytest.raises(TypeError, match="bind_inputs"):
        _provenance({}, {}, "results")  # type: ignore[call-arg]
