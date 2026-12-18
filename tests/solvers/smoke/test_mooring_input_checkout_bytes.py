"""Digest-bound mooring comparison inputs keep their bytes on every checkout (#3888)."""

import os
import re
import shutil
import subprocess
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[3]
SCRIPT = (ROOT / "scripts/prepare_mooring_qualification.py").read_text(encoding="utf-8")
INPUTS = tuple(re.findall(r'^(?:SOURCE|REFERENCE) = ROOT / "([^"]+)"', SCRIPT, re.M))


def _git(repo, *args):
    env = {k: v for k, v in os.environ.items() if not k.startswith("GIT_")}
    env.update(GIT_CONFIG_GLOBAL=os.devnull, GIT_CONFIG_NOSYSTEM="1")
    command = ["git", "-c", "user.name=t", "-c", "user.email=t@example.com",
               "-c", "core.autocrlf=true", "-c", "core.safecrlf=false", *args]
    subprocess.run(command, cwd=repo, env=env, check=True, capture_output=True)


def _checked_out_bytes(repo, attributes):
    """Commit LF copies, then check them out with CRLF translation switched on."""
    _git(repo, "init", "-q")
    (repo / ".gitattributes").write_bytes(attributes)
    for relative in INPUTS:
        (repo / relative).parent.mkdir(parents=True, exist_ok=True)
        shutil.copyfile(ROOT / relative, repo / relative)
    _git(repo, "add", ".")
    _git(repo, "commit", "-q", "-m", "inputs")
    for relative in INPUTS:
        (repo / relative).unlink()
    _git(repo, "checkout", "--", ".")
    return [(repo / relative).read_bytes() for relative in INPUTS]


def test_both_inputs_are_found_in_the_script():
    assert len(INPUTS) == 2


@pytest.mark.parametrize("protected", [True, False], ids=["attributes", "no-attributes"])
def test_checkout_translation_preserves_input_bytes(tmp_path, protected):
    attributes = (ROOT / ".gitattributes").read_bytes() if protected else b""
    expected = [(ROOT / relative).read_bytes() for relative in INPUTS]
    assert all(b"\r\n" not in data for data in expected)
    # Without the attributes the translation changes the bytes, so the check can fail.
    assert (_checked_out_bytes(tmp_path, attributes) == expected) is protected
