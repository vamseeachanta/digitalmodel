# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Check the retrieval manifest without requiring a mounted store."""
import csv
import os
from pathlib import Path, PurePosixPath
import re
import subprocess


ROOT = Path(__file__).resolve().parents[2]


def git(*args, **kwargs):
    """Run Git on this checkout, dropping bindings inherited from a hook or worktree."""
    inherited = set(subprocess.run(["git", "rev-parse", "--local-env-vars"],
                                   capture_output=True, text=True, check=True).stdout.split())
    env = {k: v for k, v in os.environ.items() if k not in inherited}
    return subprocess.run(["git", *args], cwd=ROOT, env=env, **kwargs)


def test_manifest_rows_are_well_formed_and_untracked():
    with (ROOT / "data/MANIFEST.tsv").open() as stream:
        reader = csv.DictReader(stream, delimiter="\t")
        assert reader.fieldnames == ["path", "bytes", "sha256", "store_id"]
        rows = list(reader)
    assert rows
    tracked = set(git("ls-files", "-z", capture_output=True, check=True)
                  .stdout.decode().split("\0"))
    assert "data/MANIFEST.tsv" in tracked
    assert len({r['path'] for r in rows}) == len(rows)
    for row in rows:
        path = PurePosixPath(row['path'])
        assert not path.is_absolute() and ".." not in path.parts
        assert row['path'] not in tracked
        assert int(row['bytes']) > 1048576
        digest = row['sha256']
        assert re.fullmatch(r"[0-9a-f]{64}", digest)
        assert re.fullmatch(rf"blobs/sha256/{digest[:2]}/{digest}\.[a-z0-9]+", row['store_id'])
        assert not row['path'].startswith(("tests/", "src/", "examples/"))


def test_manifest_paths_are_git_ignored():
    """A restored payload must not appear as an untracked file (#2554)."""
    with (ROOT / "data/MANIFEST.tsv").open() as stream:
        paths = [row["path"] for row in csv.DictReader(stream, delimiter="\t")]
    result = git("check-ignore", "--no-index", "--stdin", "-z",
                 input="\0".join(paths) + "\0", capture_output=True, text=True)
    assert result.returncode in (0, 1), result.stderr
    ignored = set(result.stdout.split("\0")) - {""}
    assert sorted(set(paths) - ignored) == []


def test_git_ignores_inherited_repository_bindings(monkeypatch, tmp_path):
    """A hook or worktree caller's GIT_DIR must not redirect these checks (#2554)."""
    other = tmp_path / "other"
    subprocess.run(["git", "init", "-q", str(other)], check=True)
    monkeypatch.setenv("GIT_DIR", str(other / ".git"))
    monkeypatch.setenv("GIT_WORK_TREE", str(other))
    monkeypatch.setenv("GIT_INDEX_FILE", str(other / ".git/index"))
    listed = git("ls-files", "-z", "data/MANIFEST.tsv", capture_output=True, check=True)
    assert listed.stdout.decode().split("\0")[0] == "data/MANIFEST.tsv"


def _manifest_paths():
    with (ROOT / "data/MANIFEST.tsv").open(encoding="utf-8", newline="") as stream:
        return [row["path"] for row in csv.DictReader(stream, delimiter="\t")]


def test_relocated_data_doc_does_not_call_store_payloads_tracked():
    """A paragraph naming a manifest-held path must point at the manifest (#2554)."""
    paths = _manifest_paths()
    text = (ROOT / "docs/RELOCATED-DATA.md").read_text(encoding="utf-8")
    for paragraph in re.split(r"\n\s*\n", text):
        flat = " ".join(re.sub(r"(?m)^\s*>", " ", paragraph).split())
        cited = [c.rstrip("/") for c in re.findall(r"`([^`]+)`", flat)
                 if len(PurePosixPath(c).parts) >= 3]
        held = [c for c in cited if any(p == c or p.startswith(c + "/") for p in paths)]
        if held:
            assert "data/MANIFEST.tsv" in flat, held
            assert "tracked in this repo" not in flat.casefold(), held


def test_legacy_rangegraph_csvs_are_flat_and_documented():
    """Legacy rangegraph CSVs sit flat in their folder; the exporter now nests by run."""
    roots = ("docs/domains/orcaflex/pipeline/installation/floating/24in_pipeline/"
             "monolithic/postproc/rangegraphs", "docs/domains/orcaflex/pipeline/"
             "installation/floating/24in_pipeline/monolithic/postproc/rangegraphs_env_case")
    csvs = [p for p in _manifest_paths() if p.startswith(tuple(r + "/" for r in roots))]
    assert len(csvs) == 26
    assert all(str(PurePosixPath(p).parent) in roots and p.endswith("_rangegraph.csv")
               for p in csvs)
    text = " ".join((ROOT / "docs/RELOCATED-DATA.md").read_text(encoding="utf-8").split())
    assert all(f"`{r}/`" in text for r in roots)
    assert "retained by digest" in text
