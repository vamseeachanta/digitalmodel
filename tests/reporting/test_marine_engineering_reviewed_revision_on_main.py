# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Check both marine baselines on main and every delivered digest on the branch."""
from dataclasses import replace
import hashlib
import importlib.util
import json
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
MAIN = "refs/remotes/origin/main"
REPORTS = [
    ("marine_engineering", "multi_segment.py"),
    ("marine_analysis", "simplified.py"),
]


def builder(name):
    script = ROOT / f"scripts/reports/build_{name}_module_report.py"
    spec = importlib.util.spec_from_file_location(f"{name}_report_revision", script)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


@pytest.mark.parametrize("name", [name for name, _ in REPORTS])
def test_reviewed_revision_is_on_main_and_holds_the_bound_bytes(name):
    module = builder(name)
    kit = module.kit
    path = ROOT / f"docs/reports/modules/{name}/manifest.json"
    manifest = json.loads(path.read_bytes())
    reviewed = manifest["reviewed_sources"]
    assert reviewed.keys() == manifest["sources"].keys() == set(kit.all_sources(module.SPEC))
    if kit._git("rev-parse", "--is-shallow-repository").stdout.strip() == b"true":
        pytest.skip("shallow checkout cannot prove ancestry")
    revision = manifest["reviewed_source_revision"]
    ref = MAIN if kit._git("rev-parse", "--verify", "--quiet", MAIN).returncode == 0 else "HEAD"
    assert kit._git("merge-base", "--is-ancestor", revision, ref).returncode == 0
    assert kit._git("merge-base", "--is-ancestor", revision, "HEAD").returncode == 0
    # Include the report test and styles as well as the calculation sources.
    spec = replace(module.SPEC, sources=kit.all_sources(module.SPEC))
    kit.check_reviewed_revision(spec, dict(manifest, sources=reviewed))


@pytest.mark.parametrize("name,changed", REPORTS)
def test_reviewed_revision_is_in_this_branch_and_binds_every_source_and_the_builder(name, changed):
    module = builder(name)
    report = ROOT / f"docs/reports/modules/{name}"
    manifest = json.loads((report / "manifest.json").read_bytes())
    paths = module.kit.all_sources(module.SPEC)
    current = {p: hashlib.sha256((ROOT / p).read_bytes()).hexdigest() for p in paths}
    assert current == manifest["sources"]
    differences = sorted(p for p in current if current[p] != manifest["reviewed_sources"][p])
    assert differences == manifest["changed_since_review"] == [
        f"src/digitalmodel/marine_ops/marine_analysis/catenary/{changed}"
    ]
    page = (report / "index.html").read_text(encoding="utf-8")
    assert f"Changed since review: <code>{differences[0]}</code>" in page
    assert manifest["generator"] == module.SPEC.builder
    for key in ("generator", "kit"):
        assert hashlib.sha256((ROOT / manifest[key]).read_bytes()).hexdigest() == manifest[f"{key}_sha256"]


def test_riser_reviewed_sources_match_main():
    kit = builder("marine_analysis").kit
    audit = json.loads((ROOT / "docs/audits/analytical-riser-regression.json").read_bytes())
    reviewed = audit["reviewed_sources"]
    revision = audit["source_revision"]
    if kit._git("rev-parse", "--is-shallow-repository").stdout.strip() == b"true":
        pytest.skip("shallow checkout cannot prove ancestry")
    assert kit._git("merge-base", "--is-ancestor", revision, "HEAD").returncode == 0
    for path, digest in reviewed.items():
        shown = kit._git("show", f"{revision}:{path}")
        assert shown.returncode == 0, path
        assert hashlib.sha256(shown.stdout).hexdigest() == digest, path
