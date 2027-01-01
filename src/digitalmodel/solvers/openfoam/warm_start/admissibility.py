"""Fail-closed admissibility checks from section 8.2.

The three relative comparisons use the shared ``relative_error`` operator of
:mod:`digitalmodel.infrastructure.analysis_criteria` (NIST DLMF 1.2.8, eq. 3.1.9),
``|value - reference| / |reference|``, in exact arithmetic on the shortest decimal
text of each float (#7056):

- A1 fit-vs-cycle agreement: ``FIT_CYCLE_AGREEMENT``, damped-fit asymptote
  against the latest full-cycle total mean (reference), ``<=`` 0.02, with the
  1e-9 N denominator floor kept from the earlier local expression;
- A6 speed difference: ``speed_hop_criterion``, target speed against source speed
  (reference), ``<=`` ``max_du`` (default 0.10) for a speed hop and ``<=`` 1e-6 for a
  geometry hop, no floor, so a zero source speed is NOT_EVALUATED and refuses A6;
- A7 legacy cell-count fallback: ``CELL_COUNT_MATCH``, source cells against target
  cells (reference), ``<=`` 0.10, no floor.

Each limit is this module's admissibility rule (docs/domains/openfoam/warm_start.md),
not an engineering tolerance from a standard. No limit value changed in #7056.
"""
from __future__ import annotations

import hashlib
import json
import math
import re
from dataclasses import dataclass
from decimal import Decimal
from pathlib import Path

from digitalmodel.infrastructure.analysis_criteria import Criterion, CriterionResult, Quantity

from ..convergence_audit import audit_one

#: A1: damped-fit asymptote and latest full-cycle total mean agree within 2 %.
FIT_CYCLE_AGREEMENT = Criterion(
    operator="relative_error",
    comparator="<=",
    response_unit="N",
    limit=Quantity("0.02", "1"),
    source="warm_start admissibility A1 (docs/domains/openfoam/warm_start.md): "
           "fit asymptote within 2 % of the latest cycle mean; repository rule, not from a standard",
    reference_floor=Quantity("1E-9", "N"),
    floor_source="warm_start admissibility A1 denominator floor for a zero cycle total "
                 "(value kept from the earlier local expression, #7056)",
)

#: A6 geometry hop: source and target speeds are equal to round-off.
GEOMETRY_HOP_MAX_DU = Quantity("1E-6", "1")

#: A7 legacy fallback: source and target cell counts within 10 % of the target count.
CELL_COUNT_MATCH = Criterion(
    operator="relative_error",
    comparator="<=",
    response_unit="cells",
    limit=Quantity("0.10", "1"),
    source="warm_start admissibility A7 legacy fallback (docs/domains/openfoam/warm_start.md): "
           "mesh cell counts within 10 %; repository rule, not from a standard",
)


def _exact(value, unit: str) -> Quantity | None:
    """A finite number as an exact Quantity at its shortest decimal text; None otherwise."""
    if value is None or isinstance(value, bool):
        return None
    if isinstance(value, int):
        return Quantity(Decimal(value), unit)
    value = float(value)
    if not math.isfinite(value):
        return None
    return Quantity(Decimal(repr(value)), unit)


def fit_cycle_agreement(fit, cycle) -> CriterionResult:
    """Evaluate ``FIT_CYCLE_AGREEMENT`` on the fit total against the cycle total (reference)."""
    return FIT_CYCLE_AGREEMENT.evaluate(_exact(fit, "N"), _exact(cycle, "N"))


def speed_hop_criterion(hop: str, max_du=.10) -> Criterion:
    """The A6 speed-difference criterion for a speed or geometry hop."""
    if hop == "geometry":
        limit = GEOMETRY_HOP_MAX_DU
        source = ("warm_start admissibility A6 geometry hop: equal speed to 1e-6 relative; "
                  "repository rule, not from a standard")
    else:
        limit = _exact(max_du, "1")
        if limit is None:
            raise ValueError("max_du must be a finite number")
        source = (f"warm_start admissibility A6 speed hop: |dU/U| <= max_du = {limit.value} "
                  "(default 0.10, docs/domains/openfoam/warm_start.md); repository rule, "
                  "not from a standard")
    return Criterion("relative_error", "<=", "m/s", limit, source)


def speed_difference(hop: str, u_source, u_target, max_du=.10) -> CriterionResult:
    """Evaluate the A6 criterion on the target speed against the source speed (reference)."""
    return speed_hop_criterion(hop, max_du).evaluate(_exact(u_target, "m/s"),
                                                     _exact(u_source, "m/s"))


def cell_count_match(source_cells, target_cells) -> CriterionResult:
    """Evaluate ``CELL_COUNT_MATCH`` on the source cells against the target cells (reference)."""
    return CELL_COUNT_MATCH.evaluate(_exact(source_cells, "cells"), _exact(target_cells, "cells"))


@dataclass(frozen=True)
class GateCheck:
    identifier: str
    passed: bool | None
    detail: str
    state: str | None = None


@dataclass(frozen=True)
class GateVerdict:
    checks: tuple[GateCheck, ...]

    @property
    def passed(self):
        return all(c.passed is not False for c in self.checks)

    @property
    def first_failure(self):
        return next((c.identifier for c in self.checks if c.passed is False), None)

    def render(self):
        def state(check):
            return check.state or ("PENDING" if check.passed is None else
                                   ("PASS" if check.passed else "REFUSE"))

        rows = [f"  {c.identifier} {state(c)}: {c.detail}" for c in self.checks]
        return "admissibility verdict: " + ("PASS" if self.passed else f"REFUSE ({self.first_failure})") + "\n" + "\n".join(rows)


def _provenance(case: Path) -> dict:
    path = case / "case_provenance.json"
    return json.loads(path.read_text()) if path.exists() else {}


def _dig(data: dict, *names, default=None):
    for name in names:
        value = data
        for part in name.split("."):
            value = value.get(part) if isinstance(value, dict) else None
        if value is not None:
            return value
    return default


def case_speed(case: Path) -> float:
    p = _provenance(case)
    value = _dig(p, "speed", "speed_mps", "physics.speed_mps", "hull.speed_mps", "Umean")
    if value is not None:
        return abs(float(value))
    for path in (case / "0.orig" / "U", case / "0" / "U"):
        if path.exists():
            match = re.search(r"\bUmean\s+([-+0-9.eE]+)", path.read_text(errors="ignore"))
            if match:
                return abs(float(match.group(1)))
    raise ValueError(f"cannot determine speed for {case}")


def rank_count(case: Path) -> int:
    processors = list(case.glob("processor[0-9]*"))
    if processors:
        return len(processors)
    path = case / "system" / "decomposeParDict"
    if path.exists():
        match = re.search(r"numberOfSubdomains\s+(\d+)", path.read_text())
        if match:
            return int(match.group(1))
    return 1


def mesh_digest(case: Path) -> str:
    digest = hashlib.sha256()
    mesh = case / "constant" / "polyMesh"
    for name in ("points", "faces", "owner", "neighbour", "boundary"):
        path = mesh / name
        if path.exists():
            digest.update(name.encode())
            digest.update(path.read_bytes())
    return digest.hexdigest()


def _has_mesh(case: Path) -> bool:
    return (case / "constant" / "polyMesh" / "owner").is_file()


def _mesh_cells(case: Path) -> int | None:
    owner = case / "constant" / "polyMesh" / "owner"
    if not owner.is_file():
        return None
    match = re.search(r"\bnCells\s*:\s*(\d+)", owner.read_text(errors="ignore"))
    return int(match.group(1)) if match else None


def _mesh_identity(case: Path) -> str:
    mesh = case / "constant" / "polyMesh"
    link = f", link={mesh.resolve()}" if mesh.is_symlink() else ""
    return f"sha256={mesh_digest(case)[:12]}{link}"


def _level_class(value) -> str | None:
    if value is None:
        return None
    text = str(value).strip().lower()
    aliases = {
        "r3": "80-class", "l3": "80-class", "80": "80-class", "80-class": "80-class",
        "r2": "40-class", "l2": "40-class", "40": "40-class", "40-class": "40-class",
        "r1": "20-class", "l1": "20-class", "20": "20-class", "20-class": "20-class",
    }
    if text in aliases:
        return aliases[text]
    try:
        number = float(text)
    except ValueError:
        return text
    return "80-class" if number >= 60 else ("40-class" if number >= 30 else "20-class")


def _finest_refinement_class(provenance: dict) -> str | None:
    levels = _dig(provenance, "refinement.levels")
    if levels is None:
        return None
    values = levels if isinstance(levels, list) else list(levels.values()) if isinstance(levels, dict) else [levels]
    resolutions = []
    for item in values:
        if isinstance(item, dict):
            item = _dig(item, "cells_per_wavelength", "cells-per-wavelength", "cpw", "resolution")
        try:
            resolutions.append(float(item))
        except (TypeError, ValueError):
            continue
    return _level_class(max(resolutions)) if resolutions else None


def _normal(path: Path) -> str | None:
    return re.sub(r"\s+", " ", path.read_text(errors="ignore")).strip() if path.exists() else None


def _foam_entries(path: Path) -> dict[str, str] | None:
    """Return a formatting-, comment-, and FoamFile-header-independent dictionary."""
    if not path.exists():
        return None
    text = re.sub(r"/\*.*?\*/", " ", path.read_text(errors="ignore"), flags=re.S)
    text = re.sub(r"//[^\n]*", " ", text)
    header = re.search(r"\bFoamFile\s*\{", text)
    if header:
        start = text.find("{", header.start())
        depth = 0
        for pos in range(start, len(text)):
            depth += text[pos] == "{"
            depth -= text[pos] == "}"
            if depth == 0:
                text = text[:header.start()] + text[pos + 1:]
                break
    tokens = re.findall(r'"(?:\\.|[^"\\])*"|[{};()]|[^\s{};()]+', text)
    entries: dict[str, str] = {}
    stack: list[str] = []
    index = 0
    while index < len(tokens):
        token = tokens[index]
        if token == "}":
            if stack:
                stack.pop()
            index += 1
            continue
        if index + 1 < len(tokens) and tokens[index + 1] == "{":
            stack.append(token)
            index += 2
            continue
        if token in {"{", ";"}:
            index += 1
            continue
        end = index + 1
        while end < len(tokens) and tokens[end] not in {";", "{", "}"}:
            end += 1
        if end < len(tokens) and tokens[end] == ";":
            entries[".".join((*stack, token))] = " ".join(tokens[index + 1:end])
            index = end + 1
        else:
            index += 1
    return entries


def _numeric_dictionary_match(source: Path, target: Path) -> tuple[bool, str]:
    for name in ("fvSchemes", "fvSolution"):
        left = _foam_entries(source / "system" / name)
        right = _foam_entries(target / "system" / name)
        if left == right:
            continue
        for key in sorted(set(left or {}) | set(right or {})):
            if not _foam_values_equal((left or {}).get(key), (right or {}).get(key)):
                return False, (f"{name} first difference at {key}: "
                               f"source={(left or {}).get(key)!r}, target={(right or {}).get(key)!r}")
        continue
    return True, "fvSchemes/fvSolution match semantically"


def _numeric_value(value: str | None) -> tuple[float, ...] | None:
    if value is None:
        return None
    stripped = value.strip()
    if stripped.startswith("(") and stripped.endswith(")"):
        stripped = stripped[1:-1].strip()
    elif " " in stripped:
        return None
    parts = stripped.split()
    try:
        return tuple(float(part) for part in parts)
    except ValueError:
        return None


def _foam_values_equal(left: str | None, right: str | None) -> bool:
    if left == right:
        return True
    left_numbers, right_numbers = _numeric_value(left), _numeric_value(right)
    return (left_numbers is not None and right_numbers is not None and
            len(left_numbers) == len(right_numbers) and
            all(math.isclose(a, b, rel_tol=1e-12, abs_tol=0.0)
                for a, b in zip(left_numbers, right_numbers)))


def _wall_signature(path: Path) -> str | None:
    """Compare wall treatment while deliberately excluding speed-dependent inlet data."""
    if not path.exists():
        return None
    text = path.read_text(errors="ignore")
    boundary = re.search(r"boundaryField\s*\{(.*)\}\s*$", text, re.S)
    text = boundary.group(1) if boundary else text
    blocks = []
    for match in re.finditer(r"(?m)^\s*([\w.-]+)\s*\{", text):
        patch = match.group(1).lower()
        if not any(token in patch for token in ("hull", "rudder", "boss", "wall")):
            continue
        start, depth, end = text.find("{", match.start()), 0, None
        for pos in range(start, len(text)):
            depth += text[pos] == "{"; depth -= text[pos] == "}"
            if depth == 0:
                end = pos + 1; break
        if end:
            blocks.append(re.sub(r"\bvalue\s+[^;]+;", "", text[match.start():end]))
    # Minimal test cases may not name a hull patch; BC types still expose a mismatch.
    if not blocks:
        blocks = re.findall(r"\btype\s+[\w.-]+\s*;", text)
    return re.sub(r"\s+", " ", " ".join(blocks)).strip()


def _log_settled(source: Path) -> tuple[bool, str]:
    logs = sorted(source.glob("log*"))
    ended = any("End" in p.read_text(errors="ignore") and "FOAM FATAL" not in p.read_text(errors="ignore") for p in logs)
    try:
        audit = audit_one(source.name, source, 400, 1.0, 1.0)
        verdict = audit.get("verdict")
    except Exception as exc:  # defensive: audit is a numerical fit
        return False, str(exc)
    audit_ok = verdict in {"settled", "extrapolable"}
    agreement = fit_cycle_agreement(audit.get("fit_total"), audit.get("cycle_total"))
    fit_cycle_delta = None if agreement.metric is None else float(agreement.metric)
    fit_cycle_ok = agreement.status == "PASS"
    ok = ended and (audit_ok or fit_cycle_ok)
    criterion = ("audit verdict" if audit_ok else
                 "fit-vs-cycle agreement" if fit_cycle_ok else "none")
    delta = "unavailable" if fit_cycle_delta is None else f"{100 * fit_cycle_delta:.3g}%"
    return ok, (f"criterion={criterion}, audit={verdict}, fit-vs-cycle={delta}, "
                f"clean End={ended}")


def evaluate(source: Path | None, target: Path, hop: str, *, max_du=.10,
             ranks: int | None = None, level: str | None = None,
             source_level: str | None = None,
             source_time: str = "latestTime",
             allow_pending_mesh: bool = False) -> GateVerdict:
    checks: list[GateCheck] = []
    if hop in {"speed", "geometry"}:
        if source is None:
            return GateVerdict((GateCheck("A1", False, "source required"),))
        ok, detail = _log_settled(source)
        checks.append(GateCheck("A1", ok, detail))
        # Comparing complete turbulence templates also compares types and coefficients.
        names = ("nut", "omega", "k")
        wall_ok = all(_wall_signature(source / "0.orig" / n) == _wall_signature(target / "0.orig" / n) for n in names)
        sp, tp = _provenance(source), _provenance(target)
        for key in ("yplus_target", "wall_function", "wall_treatment"):
            if key in sp or key in tp:
                wall_ok &= sp.get(key) == tp.get(key)
        checks.append(GateCheck("A2", wall_ok, "wall turbulence dictionaries/provenance match"))
        numeric, numeric_detail = _numeric_dictionary_match(source, target)
        checks.append(GateCheck("A3", numeric, numeric_detail))
        frame = all(_normal(source / p) == _normal(target / p) for p in
                    (Path("constant/hRef"), Path("constant/g"), Path("system/blockMeshDict")))
        checks.append(GateCheck("A4", frame, "reference-frame dictionaries match"))
        sr, tr = rank_count(source), ranks or rank_count(target)
        numeric = [p.name for p in source.iterdir() if p.is_dir()
                   and p.name.replace(".", "", 1).isdigit()]
        processor_numeric = [p.name for processor in source.glob("processor[0-9]*")
                             if processor.is_dir()
                             for p in processor.iterdir() if p.is_dir()
                             and p.name.replace(".", "", 1).isdigit()]
        chosen_time = (max((*numeric, *processor_numeric), key=float)
                       if source_time == "latestTime" and (numeric or processor_numeric)
                       else source_time)
        serial_fields = chosen_time != "latestTime" and all(
            (source / chosen_time / field).exists() for field in
            ("alpha.water", "U", "p_rgh", "k", "omega", "nut")
        )
        decomp_ok = sr == tr or serial_fields
        checks.append(GateCheck("A5", decomp_ok, f"source ranks={sr}, target ranks={tr}, "
                                f"time={chosen_time}, reconstructed={serial_fields}"))
        try:
            u1, u2 = case_speed(source), case_speed(target)
            speed_check = speed_difference(hop, u1, u2, max_du)
            if speed_check.metric is None:
                raise ValueError(f"speed difference not evaluated for U1={u1:g}, U2={u2:g}: "
                                 f"{speed_check.reason}")
            du = float(speed_check.metric)
            source_mesh, target_mesh = _has_mesh(source), _has_mesh(target)
            if not target_mesh and allow_pending_mesh:
                hop_ok = None
                detail = "target mesh is not staged (no constant/polyMesh or mesh-store link); comparison deferred"
            elif not source_mesh or not target_mesh:
                hop_ok = False
                detail = f"mesh unavailable: source={source_mesh}, target={target_mesh}"
            else:
                same = mesh_digest(source) == mesh_digest(target)
                speed_ok = speed_check.status == "PASS"
                hop_ok = (hop == "speed" and same and speed_ok) or (hop == "geometry" and not same and speed_ok)
                detail = (f"same_mesh={same}, source {_mesh_identity(source)}, target {_mesh_identity(target)}, "
                          f"U1={u1:g}, U2={u2:g}, |dU/U|={du:.4f}")
        except Exception as exc:
            hop_ok, detail, du = False, str(exc), 0
        checks.append(GateCheck("A6", hop_ok, detail))
        source_class = _level_class(source_level or _dig(sp, "mesh_level", "mesh.level"))
        source_reason = "explicit/provenance"
        if source_class is None:
            source_class = _finest_refinement_class(sp)
            source_reason = "refinement.levels finest resolution"
        target_class = _level_class(level or _dig(tp, "mesh_level", "mesh.level"))
        source_cells, target_cells = _mesh_cells(source), _mesh_cells(target)
        cells_match = cell_count_match(source_cells, target_cells).status == "PASS"
        if source_class is None and target_class is not None and cells_match:
            source_class = target_class
            source_reason = f"mesh cells {source_cells}/{target_cells} within 10%"
        checks.append(GateCheck("A7", source_class == target_class and source_class is not None,
                                f"source={source_class} ({source_reason}), target={target_class}"))
    else:
        checks.extend(GateCheck(i, True, "not applicable to initial-field mode")
                      for i in ("A1", "A5", "A6"))
    pcorr = target / "system" / "fvSolution"
    pcorr_ok = pcorr.exists() and re.search(r"pcorr(?:\.\*)?", pcorr.read_text()) is not None
    checks.append(GateCheck("A9", pcorr_ok, 'fvSolution contains "pcorr.*"'))
    return GateVerdict(tuple(checks))
