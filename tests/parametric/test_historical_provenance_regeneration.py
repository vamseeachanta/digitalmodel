"""Regeneration publications retain exact evidence through squash and rebase."""

from __future__ import annotations

import copy
import json
import subprocess

import pytest

from digitalmodel.parametric import historical_provenance as history


@pytest.fixture
def publication(tmp_path, tmp_path_factory, monkeypatch):
    """Publish synthetic evidence in an isolated repository under pytest's base."""
    assert tmp_path.resolve().is_relative_to(tmp_path_factory.getbasetemp().resolve())
    for name in ("GIT_DIR", "GIT_WORK_TREE", "GIT_COMMON_DIR", "GIT_INDEX_FILE",
                 "GIT_OBJECT_DIRECTORY", "GIT_ALTERNATE_OBJECT_DIRECTORIES",
                 "GIT_CONFIG_PARAMETERS", "CI", "GITHUB_ACTIONS", "GITHUB_REF",
                 "GITHUB_EVENT_NAME", "GITHUB_EVENT_PATH"):
        monkeypatch.delenv(name, raising=False)
    monkeypatch.setenv("GITHUB_REPOSITORY", "example/repository")
    monkeypatch.setenv("GIT_CONFIG_COUNT", "1")
    monkeypatch.setenv("GIT_CONFIG_KEY_0", "core.autocrlf")
    monkeypatch.setenv("GIT_CONFIG_VALUE_0", "false")
    root = tmp_path / "repository"
    root.mkdir()

    def git(*args, data=None):
        return subprocess.check_output(
            ["git", "-C", str(root), *args], input=data, stderr=subprocess.PIPE,
        ).decode().strip()

    def write(name, data):
        path = root / name
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_bytes(data)

    def commit(message, *parents):
        git("add", ".")
        args = ["commit-tree", git("write-tree")]
        for parent in parents:
            args.extend(["-p", parent])
        return git(*args, data=(message + "\n").encode())

    git("init", "-b", "main")
    git("config", "user.name", "Provenance fixture")
    git("config", "user.email", "fixture")
    write(history.INDEX, b'{"atlases": []}\n')
    base = commit("Retained base")
    git("update-ref", "refs/heads/main", base)
    git("update-ref", "refs/remotes/origin/main", base)
    spec = {"physics": "linear", "response": "value", "axes": []}
    write(history.REGISTRY, json.dumps({"workflows": [{
        "id": "toy", "basename": "toy", "input": "inputs/toy.yml", "parametric": spec,
    }]}).encode())
    write(history.REFRESH, b'SOURCE_FILES: dict = {"toy": ["response.py"]}\nSTANDARDS: dict = {}\n')
    write(history.WRAPPER, b"# Synthetic response wrapper.\n")
    write("inputs/toy.yml", b"value: 1\n")
    write("response.py", b"value = 1\n")
    fingerprint = history.legacy_fingerprint(
        spec, {}, [], b"value: 1\n", [("response.py", b"value = 1\n")],
    )
    manifest = "atlases/toy/publication/manifest.yaml"
    write(manifest, json.dumps({"provenance": {
        "workflow_id": "toy", "content_fingerprint": fingerprint, "code_version": "synthetic",
    }}).encode())
    for name in ("grid.parquet", "surrogate.json", "validation.json"):
        write("atlases/toy/publication/" + name, b"synthetic artifact\n")
    row = {
        "manifest": manifest, "workflow_id": "toy", "algorithm": "legacy-raw-v1",
        "source_publication": "first-matching-artifact-publication",
        "status": "VERIFIED", "content_fingerprint": fingerprint,
        "recorded_code_version": "synthetic",
        **history.source_record("toy", history.archive_reader(root)),
        "artifacts": {name: history.sha256(path.read_bytes()) for path in
                      (root / manifest).parent.iterdir()
                      for name in [path.relative_to(root).as_posix()]},
    }

    def publish(record, message="PR publication", *parents):
        write(history.INDEX, json.dumps({"atlases": [record]}).encode())
        head = commit(message, *(parents or (base,)))
        git("update-ref", "refs/heads/feature", head)
        git("symbolic-ref", "HEAD", "refs/heads/feature")
        return head

    head = publish(row)
    policy_reads = []

    def policy(*args):
        policy_reads.append(args)
        return {"allow_merge_commit": False, "allow_squash_merge": True,
                "allow_rebase_merge": True}

    monkeypatch.setattr(history, "_integration_policy", policy)
    return dict(root=root, git=git, write=write, commit=commit, publish=publish,
                base=base, head=head, row=row, policy_reads=policy_reads)


def ci_checkout(case, monkeypatch, kind, *, head=None):
    head = head or case["head"]
    if kind == "merge":
        merged = case["commit"]("Synthetic CI merge", case["base"], head)
        case["git"]("update-ref", "--no-deref", "HEAD", merged)
    event = case["root"].parent / "event.json"
    event.write_text(json.dumps({"pull_request": {
        "head": {"sha": head}, "base": {"sha": case["base"], "ref": "main",
                                            "repo": {"full_name": "example/repository"}},
    }}), encoding="utf-8")
    monkeypatch.setenv("GITHUB_REF", "refs/pull/17/" + kind)
    monkeypatch.setenv("GITHUB_EVENT_PATH", str(event))


def assert_publication(case, revision, publication, **kwargs):
    result = history.verify_git(case["row"], case["root"], **kwargs)
    assert result["status"] == "VERIFIED"
    assert result["fingerprint"] == case["row"]["content_fingerprint"]
    assert result["source_revision"] == revision
    assert result["publication"] == publication
    assert result["working_tree_drift"] == []
    assert case["policy_reads"] == []


@pytest.mark.parametrize("checkout", ["local", "ci-head", "ci-merge"])
@pytest.mark.parametrize("explicit", [False, True])
def test_regeneration_verifies_pr_head(publication, monkeypatch, checkout, explicit):
    case = publication
    if checkout != "local":
        ci_checkout(case, monkeypatch, checkout.removeprefix("ci-"))
    options = {"pr_head": case["head"]} if explicit else {}
    assert_publication(case, case["head"], "pr-head", **options)


@pytest.mark.parametrize(("detached", "environment"), [
    (True, {}),
    (True, {"GITHUB_REF": "refs/tags/release"}),
    (False, {"GITHUB_REF": "refs/heads/feature"}),
    (False, {"GITHUB_ACTIONS": "true"}),
    (False, {"CI": "true"}),
    (False, {"GITHUB_EVENT_NAME": "push"}),
    (False, {"GITHUB_EVENT_PATH": "event.json"}),
])
def test_implicit_head_requires_local_feature_branch(
    publication, monkeypatch, detached, environment,
):
    case = publication
    if detached:
        case["git"]("update-ref", "--no-deref", "HEAD", case["head"])
    for name, value in environment.items():
        monkeypatch.setenv(name, value)
    with pytest.raises(history.EvidenceError, match="No committed publication matches"):
        history.verify_git(case["row"], case["root"])

    case["git"]("update-ref", "refs/remotes/origin/main", case["head"])
    assert_publication(case, case["head"], "retained")


def test_detached_local_checkout_accepts_explicit_head(publication):
    case = publication
    case["git"]("update-ref", "--no-deref", "HEAD", case["head"])
    assert_publication(case, case["head"], "pr-head", pr_head=case["head"])


def test_regeneration_verifies_pr_head_ancestor(publication):
    case = publication
    case["write"]("unrelated.txt", b"Unrelated PR follow-up.\n")
    tip = case["commit"]("PR follow-up", case["head"])
    case["git"]("update-ref", "refs/heads/feature", tip)
    assert_publication(case, case["head"], "pr-head")


@pytest.mark.parametrize("checkout", ["local", "ci-head", "ci-merge"])
@pytest.mark.parametrize("changed", [False, True], ids=["unchanged", "wrapper-edit"])
def test_regeneration_integration_sources_survive_squash(
    publication, monkeypatch, checkout, changed,
):
    case = publication
    # Independent SHA-256 vector for the fixture's documented literal bytes.
    assert case["row"]["content_fingerprint"] == (
        "2cdb9bc34b8dbfadd821fcfc399a082e711dc1727df54dadf6987188f41a8696"
    )
    assert case["row"]["sources"][history.WRAPPER] == (
        "9397d0acbc0e874c7bf18b57efb3b3328e36d742ea867def5c8ffe42fae9758a"
    )
    if changed:
        case["write"](history.WRAPPER, b"# PR replacement wrapper.\n")
    else:
        case["write"]("unrelated.txt", b"Unrelated PR follow-up.\n")
    tip = case["commit"]("Follow-up after publication", case["head"])
    case["git"]("update-ref", "refs/heads/feature", tip)
    if checkout != "local":
        ci_checkout(case, monkeypatch, checkout.removeprefix("ci-"), head=tip)
    integration_tree = case["git"]("rev-parse", "HEAD^{tree}")

    def disposition():
        try:
            result = history.verify_git(case["row"], case["root"])
        except history.EvidenceError:
            return "REJECTED"
        assert result["status"] == "VERIFIED"
        assert result["fingerprint"] == (
            "2cdb9bc34b8dbfadd821fcfc399a082e711dc1727df54dadf6987188f41a8696"
        )
        return result["publication"]

    before = disposition()
    squashed = case["commit"]("Squashed integration tree", case["base"])
    assert case["git"]("rev-parse", squashed + "^{tree}") == integration_tree
    case["git"]("update-ref", "refs/heads/main", squashed)
    case["git"]("update-ref", "refs/remotes/origin/main", squashed)
    case["git"]("symbolic-ref", "HEAD", "refs/heads/main")
    monkeypatch.delenv("GITHUB_REF", raising=False)
    monkeypatch.delenv("GITHUB_EVENT_PATH", raising=False)
    after = disposition()
    assert (before, after) == (
        ("REJECTED", "REJECTED") if changed else ("pr-head", "retained")
    )


@pytest.mark.parametrize("wrapper", [
    b"", b"0\n", b"-1\n", b"nan\n", b"inf\n", b"\x00",
    b"# Synthetic response wrapper.\n\n",
], ids=["empty", "zero", "negative", "nan", "infinity", "nul", "extra-newline"])
def test_regeneration_rejects_integration_source_edge_bytes(publication, wrapper):
    case = publication
    case["write"](history.WRAPPER, wrapper)
    case["publish"](case["row"], "Source bytes changed after publication", case["head"])
    with pytest.raises(history.EvidenceError, match="Source digest mismatch"):
        history.verify_git(case["row"], case["root"])


def test_regeneration_rejects_ci_merge_source_edit(publication, monkeypatch):
    case = publication
    # Only the tree that will land differs; the authenticated PR head still matches.
    case["write"](history.WRAPPER, b"# Integration replacement wrapper.\n")
    ci_checkout(case, monkeypatch, "merge")
    with pytest.raises(history.EvidenceError, match="Source digest mismatch"):
        history.verify_git(case["row"], case["root"])


def test_regeneration_preserves_retained_source_snapshot(publication):
    case = publication
    case["git"]("update-ref", "refs/remotes/origin/main", case["head"])
    case["write"](history.WRAPPER, b"# Later wrapper with retained historical evidence.\n")
    case["publish"](case["row"], "Later sources", case["head"])
    result = history.verify_git(case["row"], case["root"])
    assert (result["status"], result["publication"]) == ("VERIFIED", "retained")
    assert result["source_revision"] == case["head"]
    assert result["fingerprint"] == (
        "2cdb9bc34b8dbfadd821fcfc399a082e711dc1727df54dadf6987188f41a8696"
    )


@pytest.mark.parametrize("form", ["symbolic", "commit"])
def test_default_branch_publication_is_not_a_pr_head(publication, form):
    """An unretained publication on main stays rejected for any retained ref form."""
    case = publication
    git = case["git"]
    git("symbolic-ref", "refs/remotes/origin/HEAD", "refs/remotes/origin/main")
    git("update-ref", "refs/heads/main", case["head"])
    git("symbolic-ref", "HEAD", "refs/heads/main")
    retained = "origin/HEAD" if form == "symbolic" else case["base"]
    with pytest.raises(history.EvidenceError, match="No committed publication matches"):
        history.verify_git(case["row"], case["root"], retained_ref=retained)


def test_symbolic_retained_ref_still_verifies_a_feature_branch(publication):
    case = publication
    case["git"]("symbolic-ref", "refs/remotes/origin/HEAD", "refs/remotes/origin/main")
    assert_publication(case, case["head"], "pr-head", retained_ref="origin/HEAD")


def test_retained_publication_behind_an_equal_merge_is_found(publication):
    """The search keeps a retained commit whose paths match the other merge parent."""
    case = publication
    git = case["git"]
    tree = git("rev-parse", case["head"] + "^{tree}")
    retained = git("commit-tree", tree, "-p", case["base"], data=b"Retained publication\n")
    feature = git("commit-tree", tree, "-p", case["base"], data=b"Feature publication\n")
    merge = git("commit-tree", tree, "-p", feature, "-p", retained, data=b"Merge main\n")
    git("update-ref", "refs/remotes/origin/main", retained)
    git("update-ref", "refs/heads/feature", merge)
    assert_publication(case, retained, "retained")


def test_multi_commit_rebase_is_retained(publication):
    case = publication
    git = case["git"]
    case["write"]("unrelated.txt", b"Follow-up.\n")
    case["commit"]("Follow-up", case["head"])
    case["write"]("upstream.txt", b"Advanced default branch.\n")
    (case["root"] / "unrelated.txt").unlink()
    published = case["commit"]("Publication, rebased", case["base"])
    case["write"]("unrelated.txt", b"Follow-up.\n")
    tip = case["commit"]("Follow-up, rebased", published)
    for ref in ("refs/heads/main", "refs/remotes/origin/main"):
        git("update-ref", ref, tip)
    git("symbolic-ref", "HEAD", "refs/heads/main")
    assert_publication(case, published, "retained")


@pytest.mark.parametrize("method", ["squash", "rebase"])
def test_regeneration_verifies_retained_after_merge(publication, method):
    case = publication
    # An advanced parent and distinct message ensure rewritten commit identities.
    main = case["git"]("commit-tree", case["git"]("rev-parse", case["base"] + "^{tree}"),
                       "-p", case["base"], data=b"Advance default branch\n")
    merged = case["commit"](method + " publication", main)
    assert merged != case["head"]
    assert case["git"]("rev-parse", merged + "^{tree}") == case["git"](
        "rev-parse", case["head"] + "^{tree}")
    assert case["git"]("rev-parse", merged + ":" + history.INDEX) == case["git"](
        "rev-parse", case["head"] + ":" + history.INDEX)
    case["git"]("update-ref", "refs/heads/main", merged)
    case["git"]("update-ref", "refs/remotes/origin/main", merged)
    case["git"]("symbolic-ref", "HEAD", "refs/heads/main")
    assert_publication(case, merged, "retained")


@pytest.mark.parametrize("artifact", ["grid.parquet", "surrogate.json", "validation.json"])
def test_artifact_only_update_is_retained_after_squash(publication, artifact):
    case = publication
    git = case["git"]
    base = case["head"]
    git("update-ref", "refs/heads/main", base)
    git("update-ref", "refs/remotes/origin/main", base)
    path = "atlases/toy/publication/" + artifact
    data = b"Revised artifact bytes.\n"
    case["write"](path, data)
    case["row"]["artifacts"][path] = history.sha256(data)
    head = case["publish"](case["row"], "Update one artifact and its digest", base)
    assert set(git("diff", "--name-only", base, head).splitlines()) == {path, history.INDEX}
    assert_publication(case, head, "pr-head")

    squash = case["commit"]("Squash artifact update", base)
    assert squash != head
    assert git("rev-parse", squash + "^{tree}") == git("rev-parse", head + "^{tree}")
    git("update-ref", "refs/heads/main", squash)
    git("update-ref", "refs/remotes/origin/main", squash)
    git("symbolic-ref", "HEAD", "refs/heads/main")
    assert_publication(case, squash, "retained")


def test_regeneration_prefers_retained_publication(publication, monkeypatch):
    case = publication
    case["git"]("update-ref", "refs/remotes/origin/main", case["head"])
    tip = case["commit"]("Unchanged feature follow-up", case["head"])
    case["git"]("update-ref", "refs/heads/feature", tip)
    git = history._git

    def retained_only(root, *args, **kwargs):
        assert args[:2] != ("rev-list", "--reverse"), "PR search ran before a retained match"
        return git(root, *args, **kwargs)

    monkeypatch.setattr(history, "_git", retained_only)
    assert_publication(case, case["head"], "retained")


@pytest.mark.parametrize("damage", [None, "artifact", "source"])
def test_migrated_publication_requires_archived_bytes(publication, monkeypatch, damage):
    case = publication
    archived = case["head"]
    row = copy.deepcopy(case["row"])
    files = {
        name: {
            "rule": "main-ancestry", "storage": "same-as-root", "mode": "100644",
            "blob": case["git"]("rev-parse", archived + ":" + name),
            "sha256": history.sha256((case["root"] / name).read_bytes()),
        }
        for name in row["sources"] | row["artifacts"]
    }
    if damage == "artifact":
        name = "atlases/toy/publication/grid.parquet"
        data = b"PR replacement artifact.\n"
        case["write"](name, data)
        row["artifacts"][name] = history.sha256(data)
    elif damage == "source":
        case["write"](history.WRAPPER, b"# PR replacement wrapper.\n")
        row.update(history.source_record("toy", history.archive_reader(case["root"])))
    # As in the legacy-evidence fixtures, model a frozen migration manifest.
    # The real publication selector must resolve this record to its archived pin.
    frozen = {
        "files": {archived: files},
        "publications": {row["manifest"]: {
            "revision": archived,
            "record_sha256": history.legacy_evidence.publication_digest(row),
        }},
    }
    monkeypatch.setattr(history.legacy_evidence, "_manifest", lambda root: frozen)
    assert history.legacy_evidence.publication_revision(case["root"], row) == archived
    head = case["publish"](row, "PR edits to migrated publication", archived)
    # Both candidate verifiers accept the committed PR bytes independently.
    history.verify_artifacts(row, case["root"], revision=head)
    history.verify_sources(row, history.git_reader(case["root"], head))
    case["row"] = row
    if damage is None:
        assert_publication(case, archived, "retained")
    else:
        with pytest.raises(history.EvidenceError, match="No committed publication matches"):
            history.verify_git(row, case["root"])
        assert case["policy_reads"] == []


@pytest.mark.parametrize("damage", ["artifact", "source", "fingerprint"])
def test_regeneration_rejects_mismatched_pr_publication(publication, damage):
    case = publication
    row = copy.deepcopy(case["row"])
    if damage == "artifact":
        name = next(name for name in row["artifacts"] if name.endswith("grid.parquet"))
        data = (case["root"] / name).read_bytes()
        case["write"](name, bytes([data[0] ^ 1]) + data[1:])
    elif damage == "source":
        data = (case["root"] / history.WRAPPER).read_bytes()
        case["write"](history.WRAPPER, bytes([data[0] ^ 1]) + data[1:])
    else:
        row["content_fingerprint"] = "0" * 64
        # Keep manifest provenance and its digest consistent, isolating reconstruction.
        manifest = json.loads((case["root"] / row["manifest"]).read_bytes())
        manifest["provenance"]["content_fingerprint"] = row["content_fingerprint"]
        data = json.dumps(manifest).encode()
        case["write"](row["manifest"], data)
        row["artifacts"][row["manifest"]] = history.sha256(data)
    case["publish"](row, "Damaged publication")
    with pytest.raises(history.EvidenceError, match="No committed publication matches"):
        history.verify_git(row, case["root"])
    assert case["policy_reads"] == []


@pytest.mark.parametrize("checkout", ["ci-head", "ci-merge"])
def test_regeneration_rejects_unauthenticated_head(publication, monkeypatch, checkout):
    case = publication
    ci_checkout(case, monkeypatch, checkout.removeprefix("ci-"))
    with pytest.raises(history.EvidenceError, match="Explicit head does not match"):
        history.verify_git(case["row"], case["root"], pr_head=case["base"])


def test_regeneration_rejects_local_head_outside_checkout(publication):
    case = publication
    unrelated = case["commit"]("Unrelated publication", case["base"])
    with pytest.raises(history.EvidenceError):
        history.verify_git(case["row"], case["root"], pr_head=unrelated)


def test_regeneration_rejects_ci_merge_only_publication(publication, monkeypatch):
    case = publication
    # The head has the row, but only the synthetic merge has the matching tree.
    path = "atlases/toy/publication/grid.parquet"
    grid = (case["root"] / path).read_bytes()
    case["write"](path, b"Different grid at the PR head.\n")
    head = case["commit"]("PR without matching artifacts", case["base"])
    case["write"](path, grid)
    ci_checkout(case, monkeypatch, "merge", head=head)
    with pytest.raises(history.EvidenceError, match="No committed publication matches"):
        history.verify_git(case["row"], case["root"])


def test_regeneration_requires_inventory_at_event_head(publication, monkeypatch):
    case = publication
    # Only the publication ancestor and the synthetic merge carry the row.
    case["write"](history.INDEX, b'{"atlases": []}\n')
    head = case["commit"]("Remove row from feature inventory", case["head"])
    case["write"](history.INDEX, json.dumps({"atlases": [case["row"]]}).encode())
    ci_checkout(case, monkeypatch, "merge", head=head)
    with pytest.raises(history.EvidenceError, match="committed inventory"):
        history.verify_git(case["row"], case["root"])


def test_regeneration_rejects_changed_artifact_after_publication(publication):
    case = publication
    case["write"]("atlases/toy/publication/grid.parquet", b"Changed after publication.\n")
    case["publish"](case["row"], "Damaged follow-up", case["head"])
    with pytest.raises(history.EvidenceError):
        history.verify_git(case["row"], case["root"])


def test_regeneration_requires_retention_on_default_branch(publication):
    case = publication
    case["git"]("update-ref", "refs/heads/main", case["head"])
    case["git"]("symbolic-ref", "HEAD", "refs/heads/main")
    with pytest.raises(history.EvidenceError, match="No committed publication matches"):
        history.verify_git(case["row"], case["root"])


def test_snapshot_reuses_history_across_atlas_versions(publication, monkeypatch):
    """A shared search must still resolve and check each publication separately."""
    case = publication
    original = case["row"]
    second = copy.deepcopy(original)
    second["manifest"] = original["manifest"].replace("/publication/", "/later/")
    second["artifacts"] = {}
    for name, digest in original["artifacts"].items():
        new_name = name.replace("/publication/", "/later/")
        case["write"](new_name, (case["root"] / name).read_bytes())
        second["artifacts"][new_name] = digest
    later = case["publish"](second, "Second atlas", case["head"])
    case["git"]("update-ref", "refs/remotes/origin/main", later)
    searches = []
    run = history._run_git

    def counted(root, *args, input_bytes=None):
        if args[0] == "log":
            searches.append(args)
        return run(root, *args, input_bytes=input_bytes)

    monkeypatch.setattr(history, "_run_git", counted)
    with history.repository_snapshot():
        assert history.verify_git(original, case["root"])["source_revision"] == case["head"]
        assert history.verify_git(second, case["root"])["source_revision"] == later
        second["artifacts"][second["manifest"]] = "0" * 64
        with pytest.raises(history.EvidenceError, match="No committed publication matches"):
            history.verify_git(second, case["root"])
    assert len(searches) == 1


def test_snapshot_shares_history_but_checks_each_publication(publication, monkeypatch):
    """Two versions with the same sources must resolve to their own artifact commits."""
    case = publication
    first = case["row"]
    second = copy.deepcopy(first)
    second["manifest"] = "atlases/toy/second/manifest.yaml"
    second["artifacts"] = {}
    for path in first["artifacts"]:
        new = path.replace("/publication/", "/second/")
        data = (case["root"] / path).read_bytes()
        if new.endswith("grid.parquet"):
            data = b"second grid\n"
        case["write"](new, data)
        second["artifacts"][new] = history.sha256(data)
    tip = case["publish"](second, "Second grid", case["head"])
    case["git"]("update-ref", "refs/remotes/origin/main", tip)

    logs = []
    run = history._run_git

    def counted(root, *args, **kwargs):
        if args[0] == "log":
            logs.append(args)
        return run(root, *args, **kwargs)

    monkeypatch.setattr(history, "_run_git", counted)
    with history.repository_snapshot():
        assert_publication(case, case["head"], "retained")
        assert_publication({**case, "row": second}, tip, "retained")
        corrupt = copy.deepcopy(second)
        corrupt["artifacts"]["atlases/toy/second/grid.parquet"] = first["artifacts"][
            "atlases/toy/publication/grid.parquet"]
        with pytest.raises(history.EvidenceError, match="No committed publication matches"):
            history.verify_git(corrupt, case["root"])
    assert len(logs) == 1
