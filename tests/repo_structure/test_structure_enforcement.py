# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Keep structure validation active in local hooks and pull requests."""

import json
from pathlib import Path

import yaml

ROOT = Path(__file__).resolve().parents[2]
CHECKER = "scripts/maintenance/verify_repo_structure.py"


def workflow(name):
    # BaseLoader preserves the GitHub Actions event key as a string.
    return yaml.load((ROOT / ".github/workflows" / name).read_text(), Loader=yaml.BaseLoader)


def test_local_structure_hook_checks_all_paths_on_every_commit():
    config = yaml.safe_load((ROOT / ".pre-commit-config.yaml").read_text())
    hooks = [hook for repo in config["repos"] if repo["repo"] == "local"
             for hook in repo["hooks"] if hook["id"] == "verify-repo-structure"]
    assert len(hooks) == 1
    hook = hooks[0]
    assert CHECKER in hook["entry"]
    assert hook["language"] == "python"
    assert "PyYAML" in hook["additional_dependencies"]
    assert hook["pass_filenames"] is False
    assert hook["always_run"] is True
    assert hook["stages"] == ["pre-commit"]
    assert not any(key in hook for key in ("files", "exclude", "types", "types_or"))


def test_structure_workflow_runs_for_every_pull_request():
    config = workflow("quality-gates.yml")
    # A path or base branch filter would miss changes to the structure contract.
    assert config["on"]["pull_request"] == {
        "types": ["opened", "synchronize", "reopened", "ready_for_review"]
    }
    job = config["jobs"]["quality-gates"]
    assert job["name"] == "Run Quality Gates"
    # Drafts included (docs/ci/rerun-rules.md, R4): no condition skips the job.
    assert "if" not in job
    assert job.get("continue-on-error", "false") == "false"
    steps = job["steps"]
    (validation,) = [step for step in steps if CHECKER in step.get("run", "")]
    assert validation["if"] == "github.event_name == 'pull_request'"
    assert validation.get("continue-on-error", "false") == "false"
    assert validation["run"].splitlines() == [
        'git update-ref "refs/remotes/origin/${GITHUB_BASE_REF}" HEAD^1',
        f"python {CHECKER} --repo . --config config/repo_structure.yml",
    ]
    assert not any("tests/repo_structure" in step.get("run", "") for step in steps)
    (checkout,) = [step for step in steps if step.get("uses", "").startswith("actions/checkout@")]
    assert checkout["with"]["fetch-depth"] == "${{ github.event_name == 'pull_request' && 2 || 0 }}"
    assert steps.index(checkout) < steps.index(validation)


def test_structure_workflow_keeps_full_validation_on_main_and_manual_runs():
    config = workflow("repo-structure.yml")
    assert set(config["on"]) == {"push", "workflow_dispatch"}
    assert config["on"]["push"] == {"branches": ["main"]}
    job = config["jobs"]["repo-structure"]
    assert "if" not in job
    assert job.get("continue-on-error", "false") == "false"
    steps = job["steps"]
    (checkout,) = [step for step in steps if step.get("uses", "").startswith("actions/checkout@")]
    assert checkout["with"]["fetch-depth"] == "0"
    assert "sparse-checkout" not in checkout["with"]
    for command in (CHECKER, "python -m pytest tests/repo_structure"):
        (step,) = [step for step in steps if command in step.get("run", "")]
        assert "if" not in step
        assert step.get("continue-on-error", "false") == "false"


def test_docs_workflow_covers_structure_and_domain_docs_with_routing_tests():
    config = workflow("docs.yml")
    caller = workflow("pages.yml")
    assert caller["jobs"]["validate"]["uses"] == "./.github/workflows/docs.yml"
    assert caller["jobs"]["build"]["needs"] == "validate"
    assert "workflow_call" in config["on"]
    assert caller["on"]["push"] == {"branches": ["main"]}
    assert caller["jobs"]["validate"]["with"]["pages_build"] == "true"
    assert workflow("pr-docs-atlas.yml")["jobs"]["docs"]["uses"] == "./.github/workflows/docs.yml"
    assert "pull_request" not in config["on"]
    steps = config["jobs"]["docs"]["steps"]
    validations = [step for step in steps
                   if "tests/docs/test_digitalmodel_routing_contract.py" in step.get("run", "")]
    assert len(validations) == 1
    assert "if" not in validations[0]
    assert validations[0].get("continue-on-error", "false") == "false"


def test_docs_workflow_checks_structure_standard_links():
    config = workflow("docs.yml")
    caller = workflow("pages.yml")
    assert caller["jobs"]["validate"]["uses"] == "./.github/workflows/docs.yml"
    assert caller["jobs"]["build"]["needs"] == "validate"
    assert "workflow_call" in config["on"]
    hooks = yaml.safe_load((ROOT / ".pre-commit-config.yaml").read_text())["repos"]
    link_hook = next(repo for repo in hooks if repo["repo"].endswith("/markdown-link-check"))
    steps = config["jobs"]["docs"]["steps"]
    checks = [
        step for step in steps
        if "config/docs-node/node_modules/.bin/markdown-link-check" in step.get("run", "")
    ]
    assert len(checks) == 1
    step = checks[0]
    # The configured hook revision is the source of the CI tool version; CI installs
    # it with npm ci from config/docs-node/package-lock.json (#9815).
    lock = json.loads((ROOT / "config" / "docs-node" / "package-lock.json").read_text())
    locked = lock["packages"]["node_modules/markdown-link-check"]["version"]
    assert locked == link_hook["rev"].removeprefix("v")
    assert "--config config/markdown-link-check.json" in step["run"]
    assert "docs/standards/repo-structure.md" in step["run"]
    assert "if" not in step
    assert step.get("continue-on-error", "false") == "false"
    assert caller["on"]["push"] == {"branches": ["main"]}
