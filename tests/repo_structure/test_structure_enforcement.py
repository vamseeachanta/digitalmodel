# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Keep structure validation active in local hooks and pull requests."""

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


def test_structure_workflow_runs_for_every_ready_pull_request():
    config = workflow("repo-structure.yml")
    assert set(config["on"]) == {"pull_request", "push", "workflow_dispatch"}
    # No path or branch filter: only the draft state delays the check, and
    # ready_for_review starts it when the draft is marked ready.
    assert config["on"]["pull_request"] == {
        "types": ["opened", "synchronize", "reopened", "ready_for_review"]
    }
    assert config["on"]["push"]["branches"] == ["main"]
    job = config["jobs"]["repo-structure"]
    assert job["if"] == (
        "${{ github.event_name != 'pull_request' || "
        "!github.event.pull_request.draft }}"
    )
    assert job.get("continue-on-error", "false") == "false"
    steps = job["steps"]
    commands = [step for step in steps if "run" in step]
    assert any(CHECKER in step["run"] for step in commands)
    assert any("tests/repo_structure" in step["run"] for step in commands)
    for step in commands:
        # The ~80 s structure tests skip pull requests (owner decision, 17 Dec 2026:
        # PR checks in 2 to 3 minutes); pushes and the nightly full run keep them.
        if "tests/repo_structure" in step["run"]:
            assert step["if"] == "github.event_name != 'pull_request'"
        elif "git update-ref" in step["run"]:
            # Shallow PR checkout: the merge commit's first parent stands in for
            # origin/<base>, so the retirement check needs no full history.
            assert step["if"] == "github.event_name == 'pull_request'"
            assert step["run"] == 'git update-ref "refs/remotes/origin/${GITHUB_BASE_REF}" HEAD^1'
        else:
            assert "if" not in step
        assert step.get("continue-on-error", "false") == "false"
    assert any(step.get("uses", "").startswith("actions/checkout@") for step in steps)


def test_docs_workflow_covers_structure_and_domain_docs_with_routing_tests():
    config = workflow("docs.yml")
    caller = workflow("pages.yml")
    assert caller["jobs"]["validate"]["uses"] == "./.github/workflows/docs.yml"
    assert caller["jobs"]["build"]["needs"] == "validate"
    assert "workflow_call" in config["on"]
    # Pull requests no longer build the docs (owner decision, 17 Dec 2026).
    assert "pull_request" not in config["on"]
    for event in ("push",):
        assert {"docs/standards/**", "docs/domains/**"} <= set(caller["on"][event]["paths"])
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
    checks = [step for step in steps if "markdown-link-check@" in step.get("run", "")]
    assert len(checks) == 1
    step = checks[0]
    # The configured hook revision is the source of the CI tool version.
    assert f"markdown-link-check@{link_hook['rev'].removeprefix('v')}" in step["run"]
    assert "--config config/markdown-link-check.json" in step["run"]
    assert "docs/standards/repo-structure.md" in step["run"]
    assert "if" not in step
    assert step.get("continue-on-error", "false") == "false"
    for event in ("push",):
        assert {"tests/repo_structure/**", "config/markdown-link-check.json"} <= set(
            caller["on"][event]["paths"]
        )
