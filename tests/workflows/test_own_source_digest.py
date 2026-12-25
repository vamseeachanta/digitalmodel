"""Own-source fingerprints of workflow modules survive a CRLF checkout (#2120)."""

import ast
import hashlib
import symtable
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.common.source_digest import source_text_sha256

WORKFLOWS = Path(__file__).resolve().parents[2] / "src" / "digitalmodel" / "workflows"
MODULES = (
    "installation_added_mass_bracket",
    "installation_added_mass_materialize",
    "installation_numerical_collect",
    "installation_numerical_compare",
    "installation_numerical_prepare",
    "structure_hydrodynamic_candidate",
    "vessel_capability_postcampaign",
)


def test_crlf_and_lf_copies_hash_alike(tmp_path):
    lf, crlf = tmp_path / "lf.py", tmp_path / "crlf.py"
    lf.write_bytes(b"x = 1\ny = 2\n")
    crlf.write_bytes(b"x = 1\r\ny = 2\r\n")
    assert source_text_sha256(crlf) == source_text_sha256(lf)


def test_lf_digest_equals_raw_digest(tmp_path):
    # Keeps digests already recorded from LF checkouts valid.
    path = tmp_path / "m.py"
    path.write_bytes(b"a\nb\n")
    assert source_text_sha256(str(path)) == hashlib.sha256(b"a\nb\n").hexdigest()


def test_lone_cr_and_non_utf8_bytes_are_kept(tmp_path):
    path = tmp_path / "m.py"
    path.write_bytes(b"a\rb\xff\r\n")
    assert source_text_sha256(path) == hashlib.sha256(b"a\rb\xff\n").hexdigest()


@pytest.mark.parametrize(
    "bad", [None, True, np.bool_(True), np.int32(3), 1.5, float("nan"), 2j, b"m.py"]
)
def test_non_path_inputs_are_refused(bad):
    with pytest.raises(TypeError):
        source_text_sha256(bad)


def test_missing_file_raises(tmp_path):
    with pytest.raises(FileNotFoundError):
        source_text_sha256(tmp_path / "absent.py")


def _hashes_raw_own_source(tree):
    """True when any call reads ``Path(__file__).read_bytes()`` straight into sha256."""
    for node in ast.walk(tree):
        if not (isinstance(node, ast.Call) and getattr(node.func, "attr", getattr(node.func, "id", None)) == "sha256"):
            continue
        for arg in node.args:
            if (isinstance(arg, ast.Call) and getattr(arg.func, "attr", None) == "read_bytes"
                    and "__file__" in ast.unparse(arg.func.value)):
                return True
    return False


@pytest.mark.parametrize("module", MODULES)
def test_workflow_own_source_digest_is_line_ending_stable(module):
    source = (WORKFLOWS / f"{module}.py").read_text(encoding="utf-8")
    tree = ast.parse(source)
    assert not _hashes_raw_own_source(tree), f"{module} hashes raw __file__ bytes"
    assert "source_text_sha256(__file__)" in source
    assert not _shadowing_scopes(source, module), f"{module} shadows source_text_sha256"


def _shadowing_scopes(source, module):
    """Scopes that bind the helper name locally, so its call would not reach the helper."""
    found, stack = [], [symtable.symtable(source, module, "exec")]
    while stack:
        table = stack.pop()
        stack.extend(table.get_children())
        if table.get_type() != "module" and "source_text_sha256" in table.get_identifiers():
            if table.lookup("source_text_sha256").is_local():
                found.append(table.get_name())
    return found
