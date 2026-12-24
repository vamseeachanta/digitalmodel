# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Fetch open CFD benchmark data from Zenodo and verify checksums (issue #4834).

Only checksums belong in git, never the files. The script reads the record's
file list from the Zenodo API and checks each download against the MD5 that
Zenodo publishes. It also checks against SHA-256 values pinned in the registry
(``open_data.<name>.files_sha256``) when there are any. The data goes to a
directory outside the repository. A ``checksums.json`` written next to the
files holds the values to pin.

    python -m digitalmodel.solvers.openfoam.benchmark_fetch zenodo-7635861 --list
    python -m digitalmodel.solvers.openfoam.benchmark_fetch zenodo-7635861 --dest ~/cfd-data/7635861
"""

from __future__ import annotations

import argparse
from collections.abc import Callable
import hashlib
import json
from pathlib import Path
import sys
from typing import IO, Any
import urllib.request

from .benchmark_registry import DEFAULT_REGISTRY, REPO_ROOT, load_registry

API = "https://zenodo.org/api/records/{record}"
Opener = Callable[[str], IO[bytes]]


class ChecksumError(RuntimeError):
    """A downloaded file does not match its published or pinned checksum."""


def _default_open(url: str) -> IO[bytes]:
    return urllib.request.urlopen(url, timeout=60)  # noqa: S310 - fixed https host


def record_id(entry_name: str, registry: dict[str, Any]) -> str:
    data = registry.get("open_data", {}).get(entry_name)
    if data is None:
        raise KeyError(f"{entry_name}: not in the registry's open_data")
    return data["doi"].rsplit("zenodo.", 1)[1]


def list_files(record: str, opener: Opener = _default_open) -> list[dict[str, Any]]:
    """File name, size, published MD5 and download link for one Zenodo record."""
    with opener(API.format(record=record)) as fh:
        meta = json.load(fh)
    files = meta.get("files") or []
    out = []
    for f in files:
        algo, _, digest = str(f.get("checksum", "")).partition(":")
        if algo != "md5" or not digest:
            raise ChecksumError(
                f"{f.get('key')}: Zenodo gives no MD5 ({f.get('checksum')!r})"
            )
        links = f.get("links", {})
        out.append(
            {
                "key": f["key"],
                "size": f.get("size"),
                "md5": digest,
                "url": links.get("content") or links.get("self"),
            }
        )
    return out


def _inside(path: Path, root: Path) -> bool:
    try:
        path.resolve().relative_to(root.resolve())
    except ValueError:
        return False
    return True


def fetch(
    entry_name: str,
    dest: Path,
    *,
    registry: dict[str, Any] | None = None,
    opener: Opener = _default_open,
    repo_root: Path = REPO_ROOT,
) -> list[dict[str, Any]]:
    """Download every file of the record into ``dest`` and verify it; return the checksum rows."""
    registry = registry if registry is not None else load_registry(DEFAULT_REGISTRY)
    if _inside(dest, repo_root):
        raise ValueError(f"{dest}: downloaded data must stay outside the repository")
    pinned = registry["open_data"][entry_name].get("files_sha256") or {}
    dest.mkdir(parents=True, exist_ok=True)
    rows = []
    for f in list_files(record_id(entry_name, registry), opener):
        target = dest / Path(f["key"]).name
        md5, sha = hashlib.md5(usedforsecurity=False), hashlib.sha256()  # noqa: S324 - matches Zenodo's published digest
        size = 0
        with opener(f["url"]) as src, target.open("wb") as out:
            for chunk in iter(lambda: src.read(1 << 20), b""):
                md5.update(chunk)
                sha.update(chunk)
                out.write(chunk)
                size += len(chunk)
        if md5.hexdigest() != f["md5"]:
            target.unlink()
            raise ChecksumError(
                f"{f['key']}: MD5 {md5.hexdigest()} differs from Zenodo's {f['md5']}"
            )
        if f["key"] in pinned and pinned[f["key"]] != sha.hexdigest():
            target.unlink()
            raise ChecksumError(
                f"{f['key']}: SHA-256 {sha.hexdigest()} differs from the pinned value"
            )
        rows.append(
            {"key": f["key"], "size": size, "md5": f["md5"], "sha256": sha.hexdigest()}
        )
    (dest / "checksums.json").write_text(
        json.dumps(rows, indent=2) + "\n", encoding="utf-8"
    )
    return rows


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(
        description="Fetch an open CFD benchmark set and verify its checksums."
    )
    parser.add_argument("name", help="registry open_data name, e.g. zenodo-7635861")
    parser.add_argument(
        "--dest", type=Path, help="target directory, outside the repository"
    )
    parser.add_argument(
        "--list", action="store_true", help="print the published checksums only"
    )
    parser.add_argument("--registry", type=Path, default=DEFAULT_REGISTRY)
    args = parser.parse_args(argv)
    registry = load_registry(args.registry)
    if args.list or args.dest is None:
        for f in list_files(record_id(args.name, registry)):
            print(f"{f['md5']}  {f['size']}  {f['key']}")
        return 0
    for row in fetch(args.name, args.dest, registry=registry):
        print(f"ok  {row['sha256']}  {row['key']}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
