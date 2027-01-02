#!/usr/bin/env python3
"""Prepare, check and upload the two capability datasets the website reads.

    python -m scripts.hf.republish_capability_datasets build   # write data/hf_publish/
    python -m scripts.hf.republish_capability_datasets check   # folder == main, offline
    python -m scripts.hf.republish_capability_datasets upload  # check, then upload (owner)
    python -m scripts.hf.republish_capability_datasets published  # remote == folder

``build`` writes the exact upload payload of each dataset under
``data/hf_publish/<dataset>/``: the files of the existing publishers
(``publish_atlas_explorer.publication_files`` and ``capability_bundle``), with a
build section appended to the data card and ``build_record.json`` holding the
commit, date, standards, editions and file digests. Column names are unchanged,
so the website needs no change (issue #5444, PRO-120).

``check`` rebuilds the payload from main's committed sources with the recorded
commit and date, and fails on any byte difference or extra file. ``upload`` runs
``check`` first and stops on a difference; it needs the owner's Hugging Face
token and publishes outward, so agents do not run it. ``published`` downloads
the remote files and compares their digests with the folder; without network it
reports ``skipped`` and exits 0.
"""

from __future__ import annotations

import argparse
import datetime as _dt
import hashlib
import json
import shutil
import subprocess
import sys
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
if str(REPO) not in sys.path:  # run as a file as well as with -m
    sys.path.insert(0, str(REPO))

from scripts.hf import capability_bundle  # noqa: E402
from scripts.hf import publish_atlas_explorer as atlas  # noqa: E402

FOLDER = REPO / "data" / "hf_publish"
RECORD = "build_record.json"
ATLAS_REPO = "aceengineer/digitalmodel-atlas-explorer"
CORROSION_REPO = "aceengineer/digitalmodel-corrosion"
# The atlas publisher uses cc-by-4.0; the corrosion bundle needs a stated
# licence and takes the same one. The owner confirms it before uploading.
CORROSION_LICENSE = "cc-by-4.0"
DATASETS = (ATLAS_REPO, CORROSION_REPO)


def _sha(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def _folder(repo_id: str) -> Path:
    return FOLDER / repo_id.split("/", 1)[1]


def _corrosion_standards() -> list[dict]:
    from digitalmodel.cathodic_protection._edition import (
        DEFAULT_EDITION,
        standard_for_edition,
    )

    # build_cathodic_protection_explorer.py passes no edition, so the engine
    # default applies.
    return [
        {"table": "cathodic_protection", "id": "DNV-RP-B401",
         "edition": DEFAULT_EDITION, "reference": standard_for_edition(DEFAULT_EDITION)},
        {"table": "galvanic_compatibility", "id": "MIL-F-14072",
         "edition": ("D, Table VI (preliminary index heuristic). Only marine and industrial "
                     "copper/passive stainless pairs use assumed flowing-seawater ranges "
                     "(Dexter Table 1)")},
    ]


def _require_current_atlases() -> None:
    """Refuse an atlas whose stored basis fingerprint differs from main's.

    A grid passes ``prepare_entry`` on its own stored validation, so a change
    to the engine without ``refresh --apply`` would publish old results
    (Codex review on #5449). ``parametric.refresh.refresh_status`` compares the
    stored fingerprint with the current spec, template, source and standard.
    """
    from digitalmodel.parametric import refresh

    wanted = {basename for _, basename in atlas.CONFIGS}
    seen, stale = set(), []
    for workflow_id in refresh.parametric_workflow_ids():
        if refresh._row(workflow_id)["basename"] not in wanted:
            continue
        status = refresh.refresh_status(workflow_id)
        seen.add(refresh._row(workflow_id)["basename"])
        if status["stale"]:
            stale.append(f"{workflow_id} ({status['reason']})")
    if stale or seen != wanted:
        missing = sorted(wanted - seen)
        raise ValueError(
            "atlas basis is not current; run python -m digitalmodel.parametric.refresh "
            f"--apply first: stale {stale or 'none'}, without a workflow row {missing or 'none'}"
        )


def _payload(repo_id: str) -> tuple[dict[str, bytes], list[dict]]:
    """Data files and cited standards of one dataset, from main's sources."""
    if repo_id == ATLAS_REPO:
        _require_current_atlases()
        root = REPO / "atlases"
        entries = [atlas.prepare_entry(root, name, base) for name, base in atlas.CONFIGS]
        standards = [
            {"table": e["name"], "id": s.get("id"), "edition": str(s.get("edition"))}
            for e in entries
            for s in (e["manifest"].get("provenance") or {}).get("standards") or []
        ]
        return atlas.publication_files(entries), standards
    if repo_id == CORROSION_REPO:
        files = capability_bundle.bundle_files(
            "digitalmodel-corrosion", license_id=CORROSION_LICENSE
        )
        return files, _corrosion_standards()
    raise ValueError(f"unknown dataset {repo_id!r}")


def expected_files(repo_id: str, commit: str, date: str) -> dict[str, bytes]:
    """The complete folder content for a build at ``commit`` on ``date``."""
    files, standards = _payload(repo_id)
    lines = [
        "",
        "## Build",
        "",
        f"Built from digitalmodel commit `{commit}` on {date} by "
        "`scripts/hf/republish_capability_datasets.py`.",
        "",
        "| Table | Standard | Edition |",
        "|---|---|---|",
        *[f"| {s['table']} | {s['id']} | {s['edition']} |" for s in standards],
        "",
        "Table: standards and editions declared by the source of each table.",
        "",
    ]
    files["README.md"] = files["README.md"].rstrip(b"\n") + b"\n" + "\n".join(lines).encode()
    # Digests of the files as uploaded, after the card's build section is added
    # (Codex review on #5449: the README digest was taken before).
    digests = {name: _sha(data) for name, data in sorted(files.items())}
    record = {
        "dataset": repo_id,
        "commit": commit,
        "date": date,
        "standards": standards,
        "files": digests,
    }
    files[RECORD] = (json.dumps(record, indent=2, sort_keys=True) + "\n").encode()
    return files


def _read_folder(path: Path) -> dict[str, bytes]:
    return {
        p.relative_to(path).as_posix(): p.read_bytes()
        for p in sorted(path.rglob("*"))
        if p.is_file()
    }


def _git_head() -> str:
    return subprocess.run(
        ["git", "rev-parse", "HEAD"], cwd=REPO, check=True,
        capture_output=True, text=True,
    ).stdout.strip()


def build(commit: str | None = None, date: str | None = None) -> None:
    commit = commit or _git_head()
    date = date or _dt.date.today().isoformat()
    for repo_id in DATASETS:
        files = expected_files(repo_id, commit, date)
        target = _folder(repo_id)
        if target.exists():
            shutil.rmtree(target)
        for name, data in files.items():
            path = target / name
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_bytes(data)
        print(f"{repo_id}: {len(files)} files in {target.relative_to(REPO)} (not published)")


def check_dataset(repo_id: str) -> list[str]:
    """Differences between the folder and a rebuild from main; empty when equal."""
    target = _folder(repo_id)
    if not (target / RECORD).is_file():
        return [f"{repo_id}: {RECORD} missing in {target.relative_to(REPO)}"]
    record = json.loads((target / RECORD).read_text(encoding="utf-8"))
    expected = expected_files(repo_id, record["commit"], record["date"])
    actual = _read_folder(target)
    problems = [f"{repo_id}: {name} missing" for name in sorted(set(expected) - set(actual))]
    problems += [f"{repo_id}: {name} not expected" for name in sorted(set(actual) - set(expected))]
    problems += [
        f"{repo_id}: {name} differs from main"
        for name in sorted(set(expected) & set(actual))
        if expected[name] != actual[name]
    ]
    return problems


def check() -> list[str]:
    problems = [p for repo_id in DATASETS for p in check_dataset(repo_id)]
    for line in problems or ["data/hf_publish matches main"]:
        print(line)
    return problems


def upload(api=None) -> dict[str, str]:
    """Check, then upload each folder in one commit and read every file back."""
    problems = check()
    if problems:
        raise SystemExit("folder does not match main; run build and review the change")
    if api is None:
        from huggingface_hub import HfApi

        api = HfApi()
    from huggingface_hub import CommitOperationAdd

    revisions = {}
    for repo_id in DATASETS:
        files = _read_folder(_folder(repo_id))
        commit = api.create_commit(
            repo_id=repo_id, repo_type="dataset",
            operations=[CommitOperationAdd(path_in_repo=n, path_or_fileobj=d)
                        for n, d in files.items()],
            commit_message="Republish from digitalmodel main (data/hf_publish)",
        )
        remote = _remote_digests(repo_id, files, revision=commit.oid, api=api)
        if remote != {n: _sha(d) for n, d in files.items()}:
            raise ValueError(f"{repo_id}: remote digest mismatch after upload")
        revisions[repo_id] = commit.oid
        print(f"{repo_id}: uploaded revision {commit.oid}")
    return revisions


def _remote_digests(repo_id, files, revision="main", api=None) -> dict[str, str]:
    from tempfile import TemporaryDirectory

    if api is None:
        from huggingface_hub import HfApi

        api = HfApi()
    out = {}
    with TemporaryDirectory(prefix="hf-check-") as cache:
        for name in files:
            path = api.hf_hub_download(repo_id=repo_id, repo_type="dataset",
                                       filename=name, revision=revision, cache_dir=cache)
            out[name] = _sha(Path(path).read_bytes())
    return out


def published(api=None) -> dict[str, str]:
    """Compare the published main revision with the folder, per dataset.

    Returns ``{dataset: "match" | "differs: ..." | "skipped: ..."}``. A network
    or Hub error is ``skipped``; a missing remote file is a difference.
    """
    status = {}
    for repo_id in DATASETS:
        files = _read_folder(_folder(repo_id))
        try:
            remote = _remote_digests(repo_id, files, api=api)
        except Exception as exc:  # noqa: BLE001 - classify below
            name = type(exc).__name__
            if name in {"EntryNotFoundError", "RemoteEntryNotFoundError"}:
                status[repo_id] = f"differs: a folder file is not published ({exc})"
            else:
                status[repo_id] = f"skipped: no network or Hub error ({name})"
            continue
        changed = sorted(n for n, d in files.items() if remote.get(n) != _sha(d))
        status[repo_id] = "match" if not changed else "differs: " + ", ".join(changed)
    for repo_id, text in status.items():
        print(f"{repo_id}: {text}")
    return status


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__,
                                     formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("action", choices=["build", "check", "upload", "published"])
    parser.add_argument("--commit", help="build only: commit to record (default HEAD)")
    parser.add_argument("--date", help="build only: ISO date to record (default today)")
    args = parser.parse_args(argv)
    if args.action == "build":
        build(args.commit, args.date)
        return 0
    if args.action == "check":
        return 1 if check() else 0
    if args.action == "upload":
        upload()
        return 0
    status = published()
    return 1 if any(s.startswith("differs") for s in status.values()) else 0


if __name__ == "__main__":
    raise SystemExit(main())
