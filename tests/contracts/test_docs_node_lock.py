"""Docs workflow Node tools come from a committed lock file (#9815).

``npx --yes markdown-link-check@3.11.2`` resolved its dependencies at run time.
On 1 Jan 2027 it picked netmask 2.1.4 one minute after publication, before the
tarball was served, and the docs build failed (E404). The same gap would take
in a harmful release as quickly. The tools are now installed with ``npm ci``
from ``config/docs-node/package-lock.json`` and Dependabot proposes updates
after a cooldown of at least 7 days.
"""

import json
import re
from pathlib import Path

import yaml

ROOT = Path(__file__).resolve().parents[2]
NODE_DIR = ROOT / "config" / "docs-node"
WORKFLOWS = ROOT / ".github" / "workflows"
# Resolves the newest version of a package at run time, outside any lock file.
UNLOCKED = re.compile(r"\bnpx\s+(--yes|-y)\b|\bnpm\s+(install|i)\s+(-g|--global)\b")


def test_no_workflow_runs_an_unlocked_npx_or_global_install():
    offenders = [
        f"{path.name}:{number}"
        for path in sorted(WORKFLOWS.glob("*.y*ml"))
        for number, line in enumerate(path.read_text(encoding="utf-8").splitlines(), 1)
        if UNLOCKED.search(line)
    ]
    assert offenders == []


def test_docs_workflow_installs_link_check_with_npm_ci_from_the_lock():
    text = (WORKFLOWS / "docs.yml").read_text(encoding="utf-8")
    assert "npm ci --prefix config/docs-node" in text
    assert "config/docs-node/node_modules/.bin/markdown-link-check" in text


def test_lock_pins_the_pre_commit_link_check_version():
    package = json.loads((NODE_DIR / "package.json").read_text(encoding="utf-8"))
    lock = json.loads((NODE_DIR / "package-lock.json").read_text(encoding="utf-8"))
    config = yaml.safe_load((ROOT / ".pre-commit-config.yaml").read_text(encoding="utf-8"))
    rev = next(
        repo["rev"] for repo in config["repos"]
        if any(hook["id"] == "markdown-link-check" for hook in repo["hooks"])
    )
    version = package["dependencies"]["markdown-link-check"]
    assert f"v{version}" == rev, "keep the workflow and the pre-commit hook on one version"
    assert lock["packages"]["node_modules/markdown-link-check"]["version"] == version
    assert all(
        entry.get("integrity") for name, entry in lock["packages"].items() if name
    ), "every locked package carries an integrity hash"


def test_dependabot_updates_the_docs_lock_after_a_cooldown():
    config = yaml.safe_load((ROOT / ".github" / "dependabot.yml").read_text(encoding="utf-8"))
    entries = [
        u for u in config["updates"]
        if u["package-ecosystem"] == "npm" and u["directory"] == "/config/docs-node"
    ]
    assert len(entries) == 1
    assert entries[0]["cooldown"]["default-days"] >= 7
