"""The one layout of the example download manifest (#4962).

Three downloaders used to write ``examples`` entries in three layouts to two
files, and the reader looked for keys that its writer never wrote. Every
downloader and reader now uses this module. Entries are keyed
``<category>/<file name>``, so files with one name in two categories are both
listed. A field the source does not give is None, never 0 or an empty string.
"""

from __future__ import annotations

import hashlib
import json
from datetime import datetime
from pathlib import Path
from typing import Any, Dict, Optional, Tuple

MANIFEST_NAME = "download_manifest.json"
LEGACY_MANIFEST_NAME = "complete_manifest.json"  # read, no longer written

SECTIONS = ("categories", "letter_categories", "zip_files", "examples", "statistics")
EXAMPLE_FIELDS = ("category", "path", "url", "zip_file", "original_path",
                  "checksum", "size", "downloaded")


def _normalised(entry: Dict[str, Any]) -> Dict[str, Any]:
    """An example entry of any earlier layout, in the one layout."""
    entry = dict(entry)
    for old, new in (("extracted_path", "path"), ("extracted", "downloaded")):
        if old in entry:
            value = entry.pop(old)
            entry.setdefault(new, value)
    return {**dict.fromkeys(EXAMPLE_FIELDS), **entry}


def load_manifest(metadata_dir: Path) -> Dict[str, Any]:
    """Read the manifest, with entries of the former second file added."""
    manifest: Dict[str, Any] = {"last_updated": None, **{name: {} for name in SECTIONS}}
    for name in (LEGACY_MANIFEST_NAME, MANIFEST_NAME):
        path = Path(metadata_dir) / name
        if not path.exists():
            continue
        saved = json.loads(path.read_text(encoding="utf-8"))
        for key, value in saved.items():
            if isinstance(value, dict) and isinstance(manifest.get(key), dict):
                manifest[key].update(value)
            else:
                manifest[key] = value
    manifest["examples"] = {k: _normalised(v) for k, v in manifest["examples"].items()}
    return manifest


def save_manifest(metadata_dir: Path, manifest: Dict[str, Any]) -> None:
    manifest["last_updated"] = datetime.now().isoformat()
    path = Path(metadata_dir) / MANIFEST_NAME
    path.write_text(json.dumps(manifest, indent=2), encoding="utf-8")


def record_example(manifest: Dict[str, Any], base_dir: Path, file_path: Path, *,
                   category: str, url: Optional[str] = None,
                   zip_file: Optional[str] = None,
                   original_path: Optional[str] = None) -> str:
    """Add one saved file; its checksum and size are read from the file."""
    content = Path(file_path).read_bytes()
    key = f"{category}/{Path(file_path).name}"
    manifest["examples"][key] = {
        "category": category,
        "path": str(Path(file_path).relative_to(base_dir)),
        "url": url,
        "zip_file": zip_file,
        "original_path": original_path,
        "checksum": hashlib.md5(content, usedforsecurity=False).hexdigest(),
        "size": len(content),
        "downloaded": datetime.now().isoformat(),
    }
    return key


def category_and_name(key: str, entry: Dict[str, Any]) -> Tuple[str, str]:
    """Category and file name of an entry, also for keys without a category."""
    category = entry.get("category")
    if category and key.startswith(f"{category}/"):
        return category, key[len(category) + 1:]
    if not category and "/" in key:
        category, _, name = key.partition("/")
        return category, name
    return category or "unknown", key
