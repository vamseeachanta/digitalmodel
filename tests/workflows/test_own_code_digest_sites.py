"""Remaining own-code digests are line-ending stable (#2120, slice 2).

Each test writes an LF and a CRLF copy of the same text and checks that the
workflow's own-code digest is the same for both, and equal to the raw SHA-256
of the LF copy so digests recorded from LF checkouts stay valid.
"""

import hashlib
import subprocess
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.common.source_digest import text_sha256
from digitalmodel.workflows import installation_priority_sequence as priority
from digitalmodel.workflows import orcaflex_reproduce as reproduce
from digitalmodel.workflows import structure_hydrodynamic_candidate as candidate
from digitalmodel.workflows import vessel_capability_postcampaign as postcampaign

LF = b"a = 1\nb = 2\n"
CRLF = b"a = 1\r\nb = 2\r\n"
LF_SHA = hashlib.sha256(LF).hexdigest()


def _pair(tmp_path, name):
    lf, crlf = tmp_path / "lf" / name, tmp_path / "crlf" / name
    for path, raw in ((lf, LF), (crlf, CRLF)):
        path.parent.mkdir(exist_ok=True)
        path.write_bytes(raw)
    return lf, crlf


def test_text_sha256_normalizes_crlf():
    assert text_sha256(CRLF) == text_sha256(LF) == LF_SHA
    assert text_sha256(b"a\rb\xff\r\n") == hashlib.sha256(b"a\rb\xff\n").hexdigest()


@pytest.mark.parametrize(
    "bad", [None, True, np.bool_(True), np.int32(3), 1.5, float("nan"), 2j,
            "a\n", bytearray(b"a"), memoryview(b"a")]
)
def test_text_sha256_refuses_non_bytes(bad):
    with pytest.raises(TypeError):
        text_sha256(bad)


def test_priority_module_hashes(tmp_path, monkeypatch):
    results = []
    for tree in ("lf", "crlf"):
        names = []
        for owner in (priority, priority.runner, priority.runner.parallel):
            name = Path(owner.__file__).name
            lf, crlf = _pair(tmp_path, name)
            monkeypatch.setattr(owner, "__file__", str(lf if tree == "lf" else crlf))
            names.append(name)
        results.append(priority._module_hashes())
    assert results[0] == results[1] == {name: LF_SHA for name in names}


def test_reproduce_workflow_sha256(tmp_path, monkeypatch):
    for name in ("orcaflex_reproduce.py", "orcaflex_reproduce_results.py"):
        _pair(tmp_path, name)
    fake = subprocess.CompletedProcess([], 0, stdout="abc\n", stderr="")
    monkeypatch.setattr(reproduce.subprocess, "run", lambda *a, **k: fake)
    digests = []
    for tree in ("lf", "crlf"):
        monkeypatch.setattr(reproduce, "__file__", str(tmp_path / tree / "orcaflex_reproduce.py"))
        digests.append(reproduce._code_identity()["workflow_sha256"])
    assert digests[0] == digests[1] == {
        "orcaflex_reproduce.py": LF_SHA, "orcaflex_reproduce_results.py": LF_SHA}


def test_candidate_code_sha256(tmp_path):
    lf_a, crlf_a = _pair(tmp_path, "a.py")
    lf_b, crlf_b = _pair(tmp_path, "b.py")
    joined = hashlib.sha256(LF + LF).hexdigest()  # same rule as before for LF files
    assert candidate._code_sha256([crlf_a, crlf_b]) == candidate._code_sha256([lf_a, lf_b]) == joined


def test_postcampaign_dependency_sha256(tmp_path):
    lf, crlf = _pair(tmp_path, "m.py")
    assert postcampaign._dependency_sha256({lf: LF}) == {str(lf): LF_SHA}
    assert postcampaign._dependency_sha256({crlf: CRLF}) == {str(crlf): LF_SHA}


def test_sensitivity_generator_digest_is_line_ending_stable():
    source = Path(candidate.__file__).with_name(
        "installation_hydrodynamic_sensitivity.py").read_text(encoding="utf-8")
    assert "'generator_sha256': source_text_sha256(__file__)" in source
    assert "_digest(__file__)" not in source
