"""The anode-design report's input-file digest must hold the inputs it shows (#2120).

Merged module defaults (keys the file does not set) stay allowed.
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
from digitalmodel.cathodic_protection.report_adapters import anode_design_report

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
