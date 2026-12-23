"""Registry of structural frame models converted to OrcaFlex text data.

The index is ``data/structural_model_registry.yml``. Each entry names its
source and licence, the converter and commit, its counts, masses, bounding
box, files and which checks passed. ``verify_entry`` recomputes the counts,
masses and bounding box from the entry's sacinp.
"""

from __future__ import annotations

import math
from pathlib import Path

import yaml

from digitalmodel.orcaflex.sacs_input import parse_sacinp

DATA_DIR = Path(__file__).resolve().parent / "data"
REGISTRY_PATH = DATA_DIR / "structural_model_registry.yml"
REQUIRED = ("id", "structure_type", "source", "converter", "node_count", "member_count",
            "structural_mass_t", "bounding_box_m", "files", "checks")


def load_registry(path: str | Path = REGISTRY_PATH) -> list[dict]:
    """Return the registry entries; raise ValueError on a malformed entry."""
    doc = yaml.safe_load(Path(path).read_text(encoding="utf-8"))
    entries = doc.get("models", [])
    ids = [e.get("id") for e in entries]
    if len(set(ids)) != len(ids):
        raise ValueError("duplicate registry id")
    for entry in entries:
        missing = [k for k in REQUIRED if k not in entry]
        if missing:
            raise ValueError(f"{entry.get('id')}: missing {missing}")
        for key in ("url", "commit", "licence"):
            if not entry["source"].get(key):
                raise ValueError(f"{entry['id']}: source.{key} is empty")
    return entries


def get_entry(model_id: str, path: str | Path = REGISTRY_PATH) -> dict:
    for entry in load_registry(path):
        if entry["id"] == model_id:
            return entry
    raise KeyError(model_id)


def entry_file(entry: dict, key: str, data_dir: Path = DATA_DIR) -> Path:
    return data_dir / entry["files"][key]


def verify_entry(entry: dict, data_dir: Path = DATA_DIR) -> list[str]:
    """Return mismatches between the entry and its sacinp (empty when all agree)."""
    problems = [f"file {k} missing" for k in entry["files"] if not entry_file(entry, k, data_dir).is_file()]
    model = parse_sacinp(entry_file(entry, "sacinp", data_dir))
    sw = model.self_weight()
    counts = {"node_count": len(model.joints), "member_count": len(model.members),
              "plate_count": len(model.plates)}
    for key, value in counts.items():
        if key in entry and entry[key] != value:
            problems.append(f"{key}: registry {entry[key]}, sacinp {value}")
    for key, value in (("structural_mass_t", sw["mass_t"]), ("member_mass_t", sw["member_mass_t"]),
                       ("plate_mass_t", sw["plate_mass_t"])):
        if key in entry and not math.isclose(entry[key], value, abs_tol=1e-4):
            problems.append(f"{key}: registry {entry[key]}, sacinp {value:.4f}")
    lo, hi = model.bounding_box()
    if any(not math.isclose(a, b, abs_tol=1e-6)
           for a, b in zip([*lo, *hi], [*entry["bounding_box_m"][0], *entry["bounding_box_m"][1]])):
        problems.append(f"bounding_box_m: sacinp {[lo, hi]}")
    return problems
