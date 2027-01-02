"""Digest-bound mooring comparison inputs keep their bytes on every checkout (#3888)."""

import hashlib
import json
import os
import re
import shutil
import subprocess
import sys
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


def _checkout(repo, attributes, autocrlf="true", paths=INPUTS):
    """Check out the staged files into a fresh directory using the selected policy."""
    _git(repo, "init", "-q")
    (repo / ".gitattributes").write_bytes(attributes)
    for relative in paths:
        (repo / relative).parent.mkdir(parents=True, exist_ok=True)
        shutil.copyfile(ROOT / relative, repo / relative)
    _git(repo, "add", ".")
    _git(repo, "-c", f"core.autocrlf={autocrlf}", "checkout-index", "--all", "--prefix=out/")
    return repo / "out"


def test_bundle_sources_pin_lf_checkout(tmp_path):
    paths = (*INPUTS,
             "docs/benchmarks/mooring_buoy/qualification.yml",
             "docs/plans/evidence/issue-2082-native.ps1",
             "scripts/orcaflex_native_model_probe.py",
             "scripts/prepare_mooring_qualification.py",
             *(f"src/digitalmodel/solvers/smoke/{name}.py" for name in (
                 "model_probe", "model_manifest", "model_data_readback", "model_proof", "model_results",
             )))
    checkout = _checkout(tmp_path, (ROOT / ".gitattributes").read_bytes(), paths=paths)
    for path in paths:
        expected = (ROOT / path).read_bytes()
        assert b"\r\n" not in expected, path
        assert (checkout / path).read_bytes() == expected, path


def _checked_out_bytes(repo, attributes):
    checkout = _checkout(repo, attributes)
    return [(checkout / relative).read_bytes() for relative in INPUTS]


def test_both_inputs_are_found_in_the_script():
    assert len(INPUTS) == 2


@pytest.mark.parametrize("protected", [True, False], ids=["attributes", "no-attributes"])
def test_checkout_translation_preserves_input_bytes(tmp_path, protected):
    attributes = (ROOT / ".gitattributes").read_bytes() if protected else b""
    expected = [(ROOT / relative).read_bytes() for relative in INPUTS]
    assert all(b"\r\n" not in data for data in expected)
    # Without the attributes the translation changes the bytes, so the check can fail.
    assert (_checked_out_bytes(tmp_path, attributes) == expected) is protected


def test_checkout_reproduces_reference_report(tmp_path):
    """Compare the entire report, including all difference classifications (#3888)."""
    # SHA-256 of the two LF inputs at a52f0ca2f, in SOURCE, REFERENCE order.
    expected = [
        "1fa7c6879eca05511a330dfd042fec39cdf21ba65f0f82b1653810b464d43be6",
        "4d389188dca4ab21ea9c9f1f8899bef35afed1affa2155329012caab0f39f036",
    ]
    reports = []
    for setting in ("false", "true"):
        repo = tmp_path / setting
        repo.mkdir()
        checkout = _checkout(repo, (ROOT / ".gitattributes").read_bytes(), setting)
        inputs = [checkout / path for path in INPUTS]
        assert [hashlib.sha256(p.read_bytes()).hexdigest() for p in inputs] == expected
        # The generator requires the seed at interpreter startup.
        output = repo / "qualification"
        env = {k: v for k, v in os.environ.items() if not k.startswith("GIT_")}
        subprocess.run(
            [sys.executable, "-c", """
import sys
from pathlib import Path
sys.modules["OrcFxAPI"] = None
from scripts import prepare_mooring_qualification as packaging
packaging.SOURCE, packaging.REFERENCE, output = map(Path, sys.argv[1:])
packaging.prepare_bundle(output)
""", *inputs, output],
            cwd=ROOT, env=dict(env, PYTHONHASHSEED="0"), check=True, timeout=60,
        )
        report = json.loads((output / "reference-differences.json").read_text(encoding="utf-8"))
        assert [report["source_sha256"], report["reference_sha256"]] == expected
        assert report["differences"] and report["reference_compatible"] is False
        assert report["native_verified"] is False and report["engineering_parity"] is False
        reports.append(report)
    assert reports[0] == reports[1]
