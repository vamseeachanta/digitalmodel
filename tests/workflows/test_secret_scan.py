"""The pull request secret scan (.github/workflows/secret-scan.yml).

The step runs as written against throwaway local repositories. Each made-up
key is built at run time, so no key is in this source.
"""

from pathlib import Path
import os
import secrets
import shutil
import subprocess

import pytest
import yaml

WORKFLOW = Path(__file__).resolve().parents[2] / ".github" / "workflows" / "secret-scan.yml"
RELEASE = "https://github.com/gitleaks/gitleaks/releases/download/v8.21.2/gitleaks_8.21.2_linux_x64.tar.gz"
ALLOW = "[extend]\nuseDefault = true\n[[rules]]\nid = \"stripe-access-token\"\n[rules.allowlist]\npaths = [\"^allowed/\"]\n"


def step() -> dict:
    return yaml.safe_load(WORKFLOW.read_text(encoding="utf-8"))["jobs"]["secret-scan"]["steps"][0]


def made_up_key() -> str:
    return "sk_" + "live_" + secrets.token_hex(16)


def test_the_scan_is_pinned_redacted_and_reads_no_checkout() -> None:
    job = yaml.safe_load(WORKFLOW.read_text(encoding="utf-8"))["jobs"]["secret-scan"]
    script = step()["run"]
    assert "5bc41815076e6ed6ef8fbecc9d9b75bcae31f39029ceb55da08086315316e3ba" in script
    assert "sha256sum --check --strict" in script
    assert "--redact" in script
    assert "--ignore-gitleaks-allow" in script
    assert "--diff-merges=remerge" in script
    assert "--shallow" not in script and "--depth" not in script
    assert "$BASE_SHA:.gitleaks.toml" in script and "$BASE_SHA:.gitleaksignore" in script
    assert not any("uses" in s for s in job["steps"])  # no checkout
    assert job["timeout-minutes"] <= 5


@pytest.fixture(scope="module")
def archive(tmp_path_factory) -> Path:
    if not shutil.which("sha256sum") or os.name == "nt":
        pytest.skip("the step runs on Linux")
    path = tmp_path_factory.mktemp("release") / "gitleaks.tar.gz"
    got = subprocess.run(["curl", "--fail", "--silent", "--location", RELEASE, "-o", str(path)], check=False)
    if got.returncode != 0:
        pytest.skip("the gitleaks release cannot be downloaded here")
    return path


class Repo:
    def __init__(self, root: Path) -> None:
        self.root = root
        root.mkdir(parents=True)
        self.git("init", "-q", "-b", "main")
        self.git("config", "uploadpack.allowFilter", "true")
        self.git("config", "uploadpack.allowAnySHA1InWant", "true")

    def git(self, *args: str) -> str:
        env = dict(os.environ, GIT_CONFIG_GLOBAL="/dev/null", GIT_AUTHOR_NAME="t", GIT_COMMITTER_NAME="t",
                   GIT_AUTHOR_EMAIL="t@example.invalid", GIT_COMMITTER_EMAIL="t@example.invalid")
        return subprocess.run(["git", "-C", str(self.root), *args], env=env, check=True, text=True,
                              capture_output=True).stdout.strip()

    def commit(self, files: dict[str, str | None]) -> str:
        for name, text in files.items():
            path = self.root / name
            if text is None:
                path.unlink()
                continue
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_text(text, encoding="utf-8")
        self.git("add", "-A")
        self.git("commit", "-q", "--allow-empty", "-m", "change")
        return self.git("rev-parse", "HEAD")


def scan(tmp_path: Path, archive: Path, base: dict, *commits: dict) -> subprocess.CompletedProcess:
    """Build a linear PR from file maps. A None value deletes a file."""
    repo = Repo(tmp_path / "origin")
    base_sha = repo.commit({"README.md": "base\n", **base})
    repo.git("checkout", "-q", "-b", "topic")
    head_sha = base_sha
    for files in commits:
        head_sha = repo.commit(files)
    repo.git("checkout", "-q", "main")
    repo.commit({"README.md": "main moved on\n"})
    return scan_range(repo, archive, base_sha, head_sha)


def scan_range(repo: Repo, archive: Path, base_sha: str, head_sha: str) -> subprocess.CompletedProcess:
    """Run the workflow against two commit IDs in a temporary repository."""
    tmp_path = repo.root.parent
    shim = tmp_path / "bin" / "curl"  # serves the downloaded release; the step still checks its SHA-256
    shim.parent.mkdir()
    shim.write_text(f'#!/bin/sh\nwhile [ "$#" -gt 1 ]; do [ "$1" = -o ] && cp "{archive}" "$2"; shift; done\n')
    shim.chmod(0o755)
    runner = tmp_path / "runner"
    runner.mkdir()
    env = dict(os.environ, PATH=f"{shim.parent}:{os.environ['PATH']}", RUNNER_TEMP=str(runner),
               BASE_SHA=base_sha, HEAD_SHA=head_sha, GIT_CONFIG_GLOBAL="/dev/null",
               REPOSITORY_URL=repo.root.as_uri())
    return subprocess.run(["bash", "-e", "-c", step()["run"]], env=env, cwd=runner, text=True, capture_output=True)


def test_a_made_up_key_fails_and_is_never_printed(tmp_path, archive) -> None:
    key = made_up_key()
    out = scan(tmp_path, archive, {}, {"app/settings.py": f'PAYMENT = "{key}"\n'}, {"notes.md": "later\n"})
    assert out.returncode != 0, out.stdout + out.stderr
    assert "stripe-access-token" in out.stdout + out.stderr
    assert key[8:] not in out.stdout + out.stderr


def test_a_clean_pull_request_passes(tmp_path, archive) -> None:
    out = scan(tmp_path, archive, {}, {"app/settings.py": "PAYMENT = None\n"})
    assert out.returncode == 0, out.stdout + out.stderr
    assert "Commits to scan: 1" in out.stdout


def test_a_key_removed_in_a_later_commit_still_fails(tmp_path, archive) -> None:
    key = made_up_key()
    out = scan(tmp_path, archive, {}, {"app/settings.py": f'PAYMENT = "{key}"\n'}, {"app/settings.py": None})
    assert out.returncode != 0, out.stdout + out.stderr


def test_only_the_base_allow_list_counts(tmp_path, archive) -> None:
    own = scan(tmp_path / "own", archive, {}, {".gitleaks.toml": ALLOW, "allowed/x.py": f'P = "{made_up_key()}"\n'})
    assert own.returncode != 0, own.stdout + own.stderr
    based = scan(tmp_path / "base", archive, {".gitleaks.toml": ALLOW}, {"allowed/x.py": f'P = "{made_up_key()}"\n'})
    assert based.returncode == 0, based.stdout + based.stderr


@pytest.mark.parametrize("after_merge", [False, True])
def test_a_key_before_merging_main_still_fails(tmp_path, archive, after_merge) -> None:
    repo = Repo(tmp_path / "origin")
    repo.commit({"README.md": "base\n"})
    repo.git("checkout", "-q", "-b", "topic")
    repo.commit({"app.py": f'PAYMENT = "{made_up_key()}"\n'})
    repo.commit({"notes.md": "later\n"})
    repo.git("checkout", "-q", "main")
    base = repo.commit({"README.md": "main moved on\n"})
    repo.git("checkout", "-q", "topic")
    repo.git("merge", "-q", "--no-edit", "main")
    if after_merge:
        repo.commit({"notes.md": "after merge\n"})
    out = scan_range(repo, archive, base, repo.git("rev-parse", "HEAD"))
    assert out.returncode == 1, out.stdout + out.stderr
    assert "stripe-access-token" in out.stdout + out.stderr
    assert f"Commits to scan: {4 if after_merge else 3}" in out.stdout


@pytest.mark.parametrize("case", ["conflict", "new_file", "base_only"])
def test_merge_scans_only_the_resolutions(tmp_path, archive, case) -> None:
    repo = Repo(tmp_path / "origin")
    repo.commit({"app.py": "base\n"})
    repo.git("checkout", "-q", "-b", "topic")
    repo.commit({"app.py": "topic\n"})
    repo.git("checkout", "-q", "main")
    payment = f'PAYMENT = "{made_up_key()}"\n'
    main_files = {"main.py": payment if case == "base_only" else "main\n"}
    base = repo.commit({"app.py": "main\n"} if case == "conflict" else main_files)
    repo.git("checkout", "-q", "topic")
    if case == "conflict":
        with pytest.raises(subprocess.CalledProcessError):
            repo.git("merge", "--no-commit", "main")
        assert repo.git("diff", "--name-only", "--diff-filter=U") == "app.py"
        head = repo.commit({"app.py": payment})
    else:
        repo.git("merge", "--no-commit", "main")
        head = repo.commit({"new.py": payment} if case == "new_file" else {})
    out = scan_range(repo, archive, base, head)
    if case == "base_only":
        assert out.returncode == 0, out.stdout + out.stderr
        assert "Commits to scan: 2" in out.stdout
    else:
        assert out.returncode == 1, out.stdout + out.stderr
        assert "stripe-access-token" in out.stdout + out.stderr
        assert head in out.stdout + out.stderr


@pytest.mark.parametrize(
    "path, expected_rule",
    [
        ("atlases/a.yaml", None),  # generic rule path exemption
        ("app/settings.py", None),  # base fingerprint
        ("b/atlases/a.yaml", "generic-api-key"),  # real directory named b
        ("atlases/payment.yaml", "stripe-access-token"),
    ],
)
def test_conflict_resolution_keeps_repository_paths(tmp_path, archive, path, expected_rule) -> None:
    """Use the repository policy and the same relative paths as a plain commit."""
    repo = Repo(tmp_path / "origin")
    config = WORKFLOW.parents[2] / ".gitleaks.toml"
    repo.commit({
        ".gitleaks.toml": config.read_text(encoding="utf-8"),
        ".gitleaksignore": "app/settings.py:generic-api-key:1\n",
        path: "base\n",
    })
    repo.git("checkout", "-q", "-b", "topic")
    repo.commit({path: "topic\n"})
    repo.git("checkout", "-q", "main")
    base = repo.commit({path: "main\n"})
    repo.git("checkout", "-q", "topic")
    with pytest.raises(subprocess.CalledProcessError):
        repo.git("merge", "--no-commit", "main")
    assert repo.git("diff", "--name-only", "--diff-filter=U") == path

    # Each hex digit occurs twice so the generic sample has constant entropy.
    token = "".join(f"{n:x}" * 2 for n in range(16))
    line = f'api_key = "{token}"\n'
    if expected_rule == "stripe-access-token":
        line = f'PAYMENT = "{made_up_key()}"\n'
    head = repo.commit({path: line})
    out = scan_range(repo, archive, base, head)
    log = out.stdout + out.stderr
    if expected_rule is None:
        assert out.returncode == 0, log
    else:
        assert out.returncode == 1, log
        assert f"{head}:{path}:{expected_rule}:1" in log, log


def test_inline_allow_cannot_hide_a_key(tmp_path, archive) -> None:
    out = scan(tmp_path, archive, {}, {"app.py": f'PAYMENT = "{made_up_key()}"  # gitleaks:allow\n'})
    assert out.returncode == 1, out.stdout + out.stderr
    assert "stripe-access-token" in out.stdout + out.stderr


def test_octopus_merge_cannot_pass_without_a_patch(tmp_path, archive) -> None:
    repo = Repo(tmp_path / "origin")
    base = repo.commit({"README.md": "base\n"})
    for branch in ("first", "second", "topic"):
        repo.git("checkout", "-q", "-b", branch, "main")
        repo.commit({f"{branch}.md": branch})
    repo.git("merge", "--no-commit", "first", "second")
    head = repo.commit({"new.py": f'PAYMENT = "{made_up_key()}"\n'})
    out = scan_range(repo, archive, base, head)
    assert out.returncode != 0, out.stdout + out.stderr
    assert "octopus merge" in out.stderr
