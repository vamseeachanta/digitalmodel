"""Record which results each GIF was rendered from, so a stale GIF is detected.

Each generator calls :func:`record` after it writes its GIF.
``tests/pipelay/test_gtm_media_sources.py`` compares the record with the
committed files and fails when the results change without a new GIF.
"""

import hashlib
import json
from pathlib import Path

MEDIA = Path(__file__).resolve().parent
RESULTS = MEDIA.parent / "results"
RECORD = MEDIA / "media_sources.json"


def results_digest(name: str) -> str:
    """SHA-256 of a results file without its run metadata (dates, versions)."""
    data = json.loads((RESULTS / name).read_text(encoding="utf-8"))
    data.pop("metadata", None)
    return hashlib.sha256(json.dumps(data, sort_keys=True).encode()).hexdigest()


def gif_digest(name: str) -> str:
    return hashlib.sha256((MEDIA / name).read_bytes()).hexdigest()


def record(gif: str, results: list[str]) -> None:
    """Write the digests of ``gif`` and of the results it was rendered from."""
    entries = json.loads(RECORD.read_text(encoding="utf-8")) if RECORD.exists() else {}
    entries[gif] = {
        "sha256": gif_digest(gif),
        "results": {name: results_digest(name) for name in results},
    }
    RECORD.write_text(json.dumps(entries, indent=2, sort_keys=True) + "\n", encoding="utf-8")
