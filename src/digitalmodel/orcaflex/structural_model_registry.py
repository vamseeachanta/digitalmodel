"""Registry of structural frame models converted to OrcaFlex text data.

The index is ``data/structural_model_registry.yml``. Each entry names its
source and licence, the converter and commit, its counts, masses, bounding
box, files and the matched-case tally (passed, failed and unsupported
checks). ``verify_entry`` recomputes the counts, masses, downward applied
load and bounding box from the entry's sacinp and reports any number that
is missing, non-finite, malformed or different.
"""

from __future__ import annotations

import numbers
from pathlib import Path

import yaml

from digitalmodel.orcaflex.sacs_input import parse_sacinp
from digitalmodel.orcaflex.sacs_matched_case import _real, _within, check_model, load_orcaflex_yml, tally

DATA_DIR = Path(__file__).resolve().parent / "data"
REGISTRY_PATH = DATA_DIR / "structural_model_registry.yml"
REQUIRED = ("id", "structure_type", "source", "converter", "node_count", "member_count", "plate_count",
            "structural_mass_t", "member_mass_t", "plate_mass_t", "applied_vertical_load_kn",
            "bounding_box_m", "files", "checks")
TOL_MASS_T = 1.0e-4  # registry values are written to 4 decimals
TOL_LOAD_KN = 1.0e-4
TOL_BOX_M = 1.0e-6


def load_registry(path: str | Path = REGISTRY_PATH) -> list[dict]:
    """Return the registry entries; raise ValueError on a malformed entry."""
    doc = yaml.safe_load(Path(path).read_text(encoding="utf-8"))
    entries = doc.get("models") if isinstance(doc, dict) else None
    if not isinstance(entries, list) or not entries or not all(isinstance(e, dict) for e in entries):
        raise ValueError("expected a non-empty list of models")
    ids = [e.get("id") for e in entries]
    if any(not isinstance(i, str) or not i.strip() for i in ids):
        raise ValueError("missing or invalid registry id")
    if len(set(ids)) != len(ids):
        raise ValueError("duplicate registry id")
    for entry in entries:
        missing = [k for k in REQUIRED if k not in entry]
        if missing:
            raise ValueError(f"{entry.get('id')}: missing {missing}")
        if not isinstance(entry["source"], dict):
            raise ValueError(f"{entry['id']}: expected a source mapping")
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


def _corners(value) -> list[float] | None:
    """Six finite coordinates from [[x, y, z], [x, y, z]], else None."""
    try:
        if isinstance(value, dict) or len(value) != 2 or any(
            isinstance(corner, dict) or len(corner) != 3 for corner in value
        ):
            return None
        coords = [_real(c) for corner in value for c in corner]
    except TypeError:
        return None
    return None if any(c is None for c in coords) else coords  # type: ignore[return-value]


def verify_entry(entry: dict, data_dir: Path = DATA_DIR) -> list[str]:
    """Return mismatches between the entry and its sacinp (empty when all agree)."""
    files = entry.get("files")
    if not isinstance(files, dict):
        return ["expected a files mapping"]
    for key, path in files.items():
        if not isinstance(path, (str, Path)):
            return [f"invalid files.{key} path"]
    problems = [f"file {k} missing" for k in files if not entry_file(entry, k, data_dir).is_file()]
    if "sacinp" not in files:
        return problems + ["missing sacinp path"]
    sacinp = entry_file(entry, "sacinp", data_dir)
    if not sacinp.is_file():
        return problems
    model = parse_sacinp(sacinp)

    if "orcaflex_yml" not in files:
        problems.append("missing orcaflex_yml path")
    else:
        path = entry_file(entry, "orcaflex_yml", data_dir)
        if path.is_file():
            checks = entry.get("checks")
            recorded = checks.get("matched_case") if isinstance(checks, dict) else None
            actual = tally(check_model(model, load_orcaflex_yml(path)))
            if recorded != actual or any(
                isinstance(v, bool) or not isinstance(v, numbers.Integral) for v in recorded.values()
            ):
                problems.append(f"matched_case: registry {recorded!r}, conversion {actual}")
    sw = model.self_weight()
    counts = {"node_count": len(model.joints), "member_count": len(model.members),
              "plate_count": len(model.plates)}
    for key, value in counts.items():
        given = entry.get(key)
        if isinstance(given, bool) or not isinstance(given, numbers.Integral) or int(given) != value:
            problems.append(f"{key}: registry {given!r}, sacinp {value}")
    downward = -sum(min(model.load_resultant(c)[0][2], 0.0) for c in model.cases())
    for key, value, tol in (("structural_mass_t", sw["mass_t"], TOL_MASS_T),
                            ("member_mass_t", sw["member_mass_t"], TOL_MASS_T),
                            ("plate_mass_t", sw["plate_mass_t"], TOL_MASS_T),
                            ("applied_vertical_load_kn", downward, TOL_LOAD_KN)):
        given = _real(entry.get(key))
        if given is None or given < 0 or not _within(given, value, tol):
            problems.append(f"{key}: registry {entry.get(key)!r}, sacinp {value:.4f}")
    lo, hi = model.bounding_box()
    given_box = _corners(entry.get("bounding_box_m"))
    if given_box is None or any(not _within(b, a, TOL_BOX_M) for a, b in zip([*lo, *hi], given_box)):
        problems.append(f"bounding_box_m: registry {entry.get('bounding_box_m')!r}, sacinp {[lo, hi]}")
    return problems
