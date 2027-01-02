"""The source-locator formatter comes from a committed lock file (#9815).

Four workflows installed ``prettier@4.0.0-alpha.8`` with ``--no-package-lock``.
Its dependency ``@prettier/cli ^0.3.0`` and everything below it were resolved
at run time, so a release minutes old could be taken in, as netmask 2.1.4 was
in the docs workflow on 1 Jan 2027. The formatter is now installed with
``npm ci`` from ``config/source-locators-node/package-lock.json`` and
Dependabot proposes updates after a cooldown of at least 7 days.
"""

import json
import re
from pathlib import Path

import pytest
import yaml

ROOT = Path(__file__).resolve().parents[2]
NODE_DIR = ROOT / "config" / "source-locators-node"
WORKFLOWS = ROOT / ".github" / "workflows"
FORMATTER_WORKFLOWS = (
    "pr-fast.yml",
    "main-after-merge.yml",
    "full-matrix-sweep.yml",
    "quality-gates-by-domain.yml",
)


def test_no_workflow_installs_npm_packages_without_a_lock_file():
    offenders = [
        f"{path.name}:{number}"
        for path in sorted(WORKFLOWS.glob("*.y*ml"))
        for number, line in enumerate(path.read_text(encoding="utf-8").splitlines(), 1)
        if "--no-package-lock" in line
    ]
    assert offenders == []


@pytest.mark.parametrize("name", FORMATTER_WORKFLOWS)
def test_formatter_is_installed_with_npm_ci_from_the_lock(name):
    text = (WORKFLOWS / name).read_text(encoding="utf-8")
    assert "config/source-locators-node/package-lock.json" in text
    assert "npm ci --prefix \"$RUNNER_TEMP/source-locators-formatter\"" in text


def test_lock_pins_the_pre_commit_prettier_version():
    package = json.loads((NODE_DIR / "package.json").read_text(encoding="utf-8"))
    lock = json.loads((NODE_DIR / "package-lock.json").read_text(encoding="utf-8"))
    config = (ROOT / ".pre-commit-config.yaml").read_text(encoding="utf-8")
    pin = re.search(r"mirrors-prettier\s+rev: v([^\s]+)", config)
    assert pin is not None
    version = package["dependencies"]["prettier"]
    assert version == pin[1], "keep the workflows and the pre-commit hook on one version"
    assert lock["packages"]["node_modules/prettier"]["version"] == version
    assert all(
        entry.get("integrity") for name, entry in lock["packages"].items() if name
    ), "every locked package carries an integrity hash"


def test_dependabot_updates_the_formatter_lock_after_a_cooldown():
    config = yaml.safe_load((ROOT / ".github" / "dependabot.yml").read_text(encoding="utf-8"))
    entries = [
        u for u in config["updates"]
        if u["package-ecosystem"] == "npm" and u["directory"] == "/config/source-locators-node"
    ]
    assert len(entries) == 1
    assert entries[0]["cooldown"]["default-days"] >= 7
