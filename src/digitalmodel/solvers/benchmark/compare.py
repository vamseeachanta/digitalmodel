"""Compare a benchmark receipt against a baseline receipt.

Fingerprints say whether the machine still gets the same answer; solve-time
ratios say whether it is still as fast. A solver version change is reported
rather than failed, but never excuses a run that did not complete.
"""

from __future__ import annotations

import math

SLOWER_RATIO = 1.20
# Written by solvers.*_version() when the install path carries no vNNN part.
UNKNOWN_VERSION = "unknown"


def _positive(value) -> bool:
    return isinstance(value, (int, float)) and math.isfinite(value) and value > 0


def _key(entry: dict) -> tuple:
    return entry["case"], entry["variant"]


def _finite_fingerprint(fp) -> bool:
    """Require a nonempty mapping of finite scalars or nonempty flat lists."""
    if not isinstance(fp, dict) or not fp:
        return False
    for value in fp.values():
        values = value if isinstance(value, list) else [value]
        if not values or not all(
            isinstance(v, (int, float)) and not isinstance(v, bool)
            and math.isfinite(v) for v in values
        ):
            return False
    return True


def _matches(new: dict, base: dict, rel: float, ab: float) -> bool:
    if (not _finite_fingerprint(new) or not _finite_fingerprint(base)
            or new.keys() != base.keys()):
        return False
    for key in base:
        if isinstance(new[key], list) != isinstance(base[key], list):
            return False
        xs = new[key] if isinstance(new[key], list) else [new[key]]
        ys = base[key] if isinstance(base[key], list) else [base[key]]
        if len(xs) != len(ys) or not all(
            math.isclose(x, y, rel_tol=rel, abs_tol=ab) for x, y in zip(xs, ys)
        ):
            return False
    return True


def tolerances(new: dict, base: dict) -> tuple[float, float]:
    """Relative and absolute tolerance for a pair of entries (the looser of each)."""
    def limit(key, default):
        values = [entry.get(key, default) for entry in (base, new)]
        if any(isinstance(x, bool) or not isinstance(x, (float, int))
               or not math.isfinite(x) or x < 0 for x in values):
            raise ValueError(f"{key} must be finite and nonnegative")
        return max(values)

    return limit("rel_tol", 1e-6), limit("abs_tol", 0.0)


def differing_keys(new: dict, base: dict) -> list:
    """Fingerprint keys that are missing on one side or differ beyond tolerance."""
    rel, ab = tolerances(new, base)
    fn, fb = new.get("fingerprint") or {}, base.get("fingerprint") or {}
    return [key for key in sorted(set(fn) | set(fb), key=str)
            if key not in fn or key not in fb
            or not _matches({key: fn[key]}, {key: fb[key]}, rel, ab)]


def version_recorded(version) -> bool:
    """True for a solver-version string that names a version.

    None, numbers, blanks and the solvers' own ``UNKNOWN_VERSION`` sentinel
    (any case, surrounding blanks ignored) are missing evidence.
    """
    return (isinstance(version, str) and bool(version.strip())
            and version.strip().casefold() != UNKNOWN_VERSION)


def fingerprint_status(new: dict, base: dict) -> str:
    """FAILED, INPUT_CHANGED, MATCH, VERSION_CHANGED or MISMATCH for two entries."""
    for entry in (new, base):
        count = entry.get("n_ok")
        if (type(count) is not int or count <= 0
                or not _finite_fingerprint(entry.get("fingerprint"))
                or entry.get("fingerprint_consistent") is not True
                or entry.get("complete", True) is not True):
            return "FAILED"
    if new.get("input_sha256") != base.get("input_sha256"):
        return "INPUT_CHANGED"
    rel, ab = tolerances(new, base)
    if _matches(new["fingerprint"], base["fingerprint"], rel, ab):
        return "MATCH"
    versions = new.get("solver_version"), base.get("solver_version")
    if all(map(version_recorded, versions)) and versions[0] != versions[1]:
        return "VERSION_CHANGED"
    return "MISMATCH"


def compare(new: dict, base: dict, slower_ratio: float = SLOWER_RATIO) -> dict:
    if new.get("pack_version") != base.get("pack_version"):
        raise ValueError(
            f"pack version {new.get('pack_version')} cannot be compared with "
            f"baseline pack version {base.get('pack_version')}"
        )
    if not base["results"]:
        raise ValueError("empty baseline cannot establish agreement")
    indices = []
    for name, receipt in (("baseline", base), ("new", new)):
        index = {}
        for entry in receipt["results"]:
            key = _key(entry)
            if key in index:
                raise ValueError(f"duplicate case/variant identity in {name}: {key}")
            index[key] = entry
        indices.append(index)
    baseline, found = indices
    surplus = found.keys() - baseline.keys()
    if surplus:
        raise ValueError(f"entry membership differs: surplus case/variant identities {surplus}")
    ineligible = [_key(e) for e in base["results"] if not e.get("baseline_eligible")]
    if ineligible:
        raise ValueError(f"baseline entries are not baseline-eligible: {ineligible}")

    rows = []
    for b in base["results"]:
        n = found.get(_key(b))
        row = {"case": b["case"], "variant": b["variant"]}
        if n is None:
            row.update(fingerprint="MISSING", timing="-")
        elif any("repeats" in receipt and entry.get("n_ok") != receipt["repeats"]
                 for receipt, entry in ((base, b), (new, n))):
            row.update(fingerprint="FAILED", timing="-")
        elif (status := fingerprint_status(n, b)) in ("FAILED", "INPUT_CHANGED"):
            row.update(fingerprint=status, timing="-")
        else:
            row["fingerprint"] = status
            new_t = (n.get("solve_s") or {}).get("median")
            base_t = (b.get("solve_s") or {}).get("median")
            same_basis = n.get("timing_basis", "solver") == b.get("timing_basis", "solver")
            if not (same_basis and _positive(new_t) and _positive(base_t)):
                row["timing"] = "NOT_COMPARABLE"
            else:
                ratio = new_t / base_t
                row["time_ratio"] = round(ratio, 3)
                row["timing"] = ("SLOWER" if ratio > slower_ratio
                                 else "FASTER" if ratio < 1 / slower_ratio else "OK")
        rows.append(row)
    ok = all(r["fingerprint"] in ("MATCH", "VERSION_CHANGED") for r in rows)
    return {"baseline_machine": base.get("machine_label"),
            "machine": new.get("machine_label"), "rows": rows, "ok": ok}
