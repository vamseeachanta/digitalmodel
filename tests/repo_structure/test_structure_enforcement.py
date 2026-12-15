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


def test_structure_workflow_covers_restricted_paths_and_rule_changes():
    config = workflow("repo-structure.yml")
    assert set(config["on"]) == {"pull_request", "push", "workflow_dispatch"}
    trigger = config["on"]["pull_request"]
    assert trigger["types"] == ["opened", "synchronize", "reopened", "ready_for_review"]
    paths = trigger["paths"]
    assert paths[0] == "**"  # New and forbidden top-level directories.
    rules = yaml.safe_load((ROOT / "config/repo_structure.yml").read_text())
    for path in [*rules["forbidden_patterns"], *rules["generated_retirement_patterns"],
                 CHECKER, "config/repo_structure.yml", "config/generated_retirements.yml",
                 "tests/repo_structure/**"]:
        assert paths.index("!" + path.split("/")[0] + "/**") < paths.index(path)
    for group in ("generated_patterns", "ci_artifact_patterns"):
        for path in rules[group]:
            excluded_root = "!" + path.split("/")[0] + "/**"
            if excluded_root in paths:
                assert path in paths, (group, path)
                assert paths.index(excluded_root) < paths.index(path), (group, path)
    assert paths.index("**/*.ipynb") > max(i for i, path in enumerate(paths) if path.startswith("!"))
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
        assert "if" not in step
        assert step.get("continue-on-error", "false") == "false"
    assert any(step.get("uses", "").startswith("actions/checkout@") for step in steps)


def test_docs_workflow_covers_structure_and_domain_docs_with_routing_tests():
    config = workflow("docs.yml")
    for event in ("push", "pull_request"):
        assert {"docs/standards/**", "docs/domains/**"} <= set(config["on"][event]["paths"])
    steps = config["jobs"]["docs"]["steps"]
    validations = [step for step in steps
                   if "tests/docs/test_digitalmodel_routing_contract.py" in step.get("run", "")]
    assert len(validations) == 1
    assert "if" not in validations[0]
    assert validations[0].get("continue-on-error", "false") == "false"


def test_docs_workflow_checks_structure_standard_links():
    config = workflow("docs.yml")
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
    for event in ("push", "pull_request"):
        assert {"tests/repo_structure/**", "config/markdown-link-check.json"} <= set(
            config["on"][event]["paths"]
        )
