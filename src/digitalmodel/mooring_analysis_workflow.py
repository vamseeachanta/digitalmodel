"""Offline generic-vessel case inventory, native YAML generation, analytical
screens and metric review.

The OrcaFlex binding (OrcFxAPI) is never imported; ``generate_models`` imports
the offline template loader and YAML validator only when it is called. API RP 2SK and DNV-OS-E301 limits are
intentionally absent: the caller supplies a condition-specific criterion.
"""

from __future__ import annotations

import copy
import hashlib
import json
import math
from collections.abc import Mapping
from pathlib import Path

import yaml

from digitalmodel.common import validate
from digitalmodel.common.limits import display_round, within_limit

# Proposed enumeration for issue 2426, not standard-required directional coverage.
HEADINGS_DEG = tuple(range(0, 360, 45))
TEMPLATE_ROOT = Path("docs/domains/orcaflex/templates/mooring_systems")
CATENARY_SOURCE = (
    "MoorPy Catenary.py, ProfileType 2, inextensible frictionless limit; "
    "https://github.com/NREL/MoorPy/blob/main/moorpy/Catenary.py"
)
LINEAR_SOURCE = (
    "OpenStax University Physics Volume 1 (2016), section 15.1, "
    "linear restoring force; "
    "https://openstax.org/books/university-physics-volume-1/pages/15-1-simple-harmonic-motion"
)


def _finite(value, name, *, positive=False):
    if isinstance(value, bool) or not isinstance(value, (int, float)):
        raise ValueError(f"{name} must be numeric")
    if not math.isfinite(value) or (positive and value <= 0):
        raise ValueError(
            f"{name} must be finite" + (" and positive" if positive else "")
        )
    return value


def build_case_table(repo_root: Path, damaged_lines: dict | None = None) -> list[dict]:
    """Read generic templates; return planning cases, never solver-ready models.

    Headings are proposed co-directional wave/current headings in the template
    global convention. Original environmental values remain unchanged as evidence.
    The digest binds template bytes and case selection, not a native solver input.
    """
    cases = []
    damaged_lines = damaged_lines or {}
    if set(damaged_lines) - {"spread", "turret"}:
        raise ValueError("unknown damaged line system")
    for system in ("spread", "turret"):
        path = TEMPLATE_ROOT / f"{system}_mooring_hybrid/base/{system}_mooring_base.yml"
        raw = (Path(repo_root) / path).read_bytes()
        template = yaml.safe_load(raw)
        names = [line["Name"] for line in template["Lines"]]
        removed = damaged_lines.get(system)
        if removed is not None and removed not in names:
            raise ValueError(f"damaged line is absent from {system} template")
        for condition in ("intact", "damaged"):
            for heading in HEADINGS_DEG:
                selected = removed if condition == "damaged" else None
                selection = [system, condition, heading, selected]
                digest = hashlib.sha256(
                    raw + json.dumps(selection).encode()
                ).hexdigest()
                cases.append(
                    {
                        "case_id": f"{system}-{condition}-{heading:03d}",
                        "system": system,
                        "condition": condition,
                        "heading_deg": heading,
                        "removed_line": selected,
                        "active_lines": [n for n in names if n != selected],
                        "basis_sha256": digest,
                        "environment": {
                            "source": path.as_posix() + "#Environment",
                            "units": "template SI units; angles in degrees",
                            "values": template["Environment"],
                        },
                        "model_status": "NOT_EVALUATED",
                        "limitations": (
                            "damaged line unspecified"
                            if condition == "damaged" and selected is None
                            else "physical input readiness and native model validation pending"
                        ),
                    }
                )
    return cases


_CASE_KEYS = ("case_id", "system", "condition", "heading_deg", "removed_line", "basis_sha256")


def _check_references(model):
    """Raise on duplicate lines, undefined section line types or dangling ends.

    Covers only these reference classes; vessel types and geometry are unchecked.
    """
    names = [line["Name"] for line in model["Lines"]]
    if len(names) != len(set(names)):
        raise ValueError("duplicate line name")
    types = {t["Name"] for t in model.get("LineTypes", [])}
    objects = {"Anchored", "Fixed"} | {
        o["Name"] for key in ("Vessels", "6DBuoys", "3DBuoys") for o in model.get(key, [])
    }
    for line in model["Lines"]:
        for row in line.get("LineType, Length, TargetSegmentLength", []):
            if row[0] not in types:
                raise ValueError(f"{line['Name']}: undefined line type {row[0]}")
        for end in ("EndAConnection", "EndBConnection"):
            if line.get(end) not in objects:
                raise ValueError(f"{line['Name']}: dangling {end} connection")
    for buoy in model.get("6DBuoys", []):
        if "Connection" in buoy and buoy["Connection"] not in objects | {"Free"}:
            raise ValueError(f"{buoy['Name']}: dangling buoy connection")


def generate_models(cases, repo_root, output_dir) -> list[dict]:
    """Write one inlined native YAML per generatable case; never run a solver.

    ``cases`` is a non-empty list of unmodified ``build_case_table`` records from
    ``repo_root``; any stale or altered record raises ``ValueError`` before any
    write. Damaged cases without a removed line are skipped (NOT_EVALUATED).
    Models are topologically and schema checked only: native loadability and
    line geometry are not established.
    """
    import os

    from digitalmodel.solvers.orcaflex.calm_workflow import _load_generic
    from digitalmodel.solvers.orcaflex.yaml_utils import OrcaFlexDumper
    from digitalmodel.solvers.orcaflex.yaml_validator import OrcaFlexYAMLValidator

    for name, value in (("repo_root", repo_root), ("output_dir", output_dir)):
        if not isinstance(value, (str, os.PathLike)) or not str(value).strip():
            raise ValueError(f"{name} must be a non-empty path")
    if not isinstance(cases, list) or not cases:
        raise ValueError("cases must be a non-empty list of case records")
    if not all(isinstance(c, dict) and set(_CASE_KEYS) <= set(c) for c in cases):
        raise ValueError("each case must be a build_case_table record")
    removed = {}
    try:
        for c in cases:
            if c["condition"] == "damaged" and c["removed_line"] is not None:
                if removed.setdefault(c["system"], c["removed_line"]) != c["removed_line"]:
                    raise ValueError("conflicting removed lines for one system")
        fresh = {c["case_id"]: c for c in build_case_table(Path(repo_root), removed)}
        stale = [
            json.dumps([c[k] for k in _CASE_KEYS], allow_nan=False)
            != json.dumps([fresh.get(c["case_id"], {}).get(k) for k in _CASE_KEYS])
            for c in cases
        ]
    except (TypeError, ValueError, KeyError) as error:
        raise ValueError(f"case basis digest mismatch; rebuild the case table ({error})")
    if any(stale) or len({c["case_id"] for c in cases}) != len(cases):
        raise ValueError("case basis digest mismatch; rebuild the case table")

    root, output = Path(repo_root), Path(output_dir)
    bases, models = {}, []
    for case in (fresh[c["case_id"]] for c in cases):
        if case["condition"] == "damaged" and case["removed_line"] is None:
            models.append((case, None))
            continue
        system = case["system"]
        if system not in bases:
            path = root / TEMPLATE_ROOT / f"{system}_mooring_hybrid/base/{system}_mooring_base.yml"
            sources = {}
            bases[system] = (_load_generic(path, root, sources), sources)
        model = copy.deepcopy(bases[system][0])
        for wave in model["Environment"]["WaveTrains"]:
            wave["WaveDirection"] = case["heading_deg"]
        model["Environment"]["RefCurrentDirection"] = case["heading_deg"]
        model["Lines"] = [ln for ln in model["Lines"] if ln["Name"] != case["removed_line"]]
        _check_references(model)
        models.append((case, yaml.dump(model, Dumper=OrcaFlexDumper, sort_keys=False).encode()))
    for case, raw in models:
        target = output / f"{case['case_id']}.yml"
        if raw is not None and target.exists() and target.read_bytes() != raw:
            raise ValueError(f"existing model {target.name} differs; choose a new output directory")

    output.mkdir(parents=True, exist_ok=True)
    records = []
    for case, raw in models:
        record = {
            "case_id": case["case_id"],
            "basis_sha256": case["basis_sha256"],
            "model_file": None,
            "model_sha256": None,
            "sources": {},
            "yaml_valid": None,
            "yaml_warnings": [],
            "native_status": "NOT_EVALUATED",
            "reason": "damaged line unspecified",
        }
        if raw is not None:
            target = output / f"{case['case_id']}.yml"
            if not target.exists():
                target.write_bytes(raw)
            result = OrcaFlexYAMLValidator().validate_file(target)
            if not result.valid:
                raise ValueError(
                    "generated YAML validation failed: "
                    + "; ".join(i.message for i in result.errors)
                )
            record.update(
                model_file=target.name,
                model_sha256=hashlib.sha256(raw).hexdigest(),
                sources=dict(bases[case["system"]][1]),
                yaml_valid=True,
                yaml_warnings=[i.message for i in result.warnings],
                reason="native loading, statics and dynamics need the licensed solver",
            )
        records.append(record)
    return records


def catenary_screen(horizontal_kn, weight_kn_m, height_m, length_m) -> dict:
    """Uniform inextensible line with frictionless horizontal touchdown.

    Same grounded-line regime as orcaflex.mooring_design.solve_catenary,
    expressed directly in submerged force/length without a gravity assumption.
    H and h prescribe the anchor radius; this does not solve fixed-end geometry.
    """
    for name, value in locals().copy().items():
        _finite(value, name, positive=True)
    # MoorPy Catenary.py ProfileType 2: h=(sqrt(H²+V²)-H)/w,
    # V=w*s. Hence s²=h²+2*(H/w)*h; T=H+w*h (inelastic limit).
    a = horizontal_kn / weight_kn_m
    suspended = math.sqrt(height_m * (height_m + 2 * a))
    if suspended > length_m:
        raise ValueError(
            "fully suspended regime requires a different geometry solution"
        )
    horizontal = a * math.acosh(1 + height_m / a)
    return {
        "top_tension_kn": horizontal_kn + weight_kn_m * height_m,
        "suspended_length_m": suspended,
        "grounded_length_m": length_m - suspended,
        "anchor_radius_m": horizontal + length_m - suspended,
        "source": CATENARY_SOURCE,
    }


def linear_offset(force_xy_kn, stiffness_kn_m) -> tuple[float, float]:
    """Solve K q = F for a supplied symmetric positive-definite horizontal K.

    OpenStax (2016) section 15.1: linear restoring force F=-k*x;
    this is its two-dimensional static equilibrium extension. K must be
    independently established for this arrangement AND damage condition.
    Yaw, slack-line changes and nonlinear load redistribution are excluded.
    """
    if isinstance(force_xy_kn, Mapping) or isinstance(stiffness_kn_m, Mapping) or any(
        isinstance(row, Mapping) for row in stiffness_kn_m
    ):
        raise ValueError("force and stiffness require ordered components")
    if len(force_xy_kn) != 2 or len(stiffness_kn_m) != 2:
        raise ValueError("force and stiffness must have two horizontal dimensions")
    if any(len(row) != 2 for row in stiffness_kn_m):
        raise ValueError("stiffness must be two by two")
    fx, fy = (_finite(v, "force") for v in force_xy_kn)
    (a, b), (c, d) = stiffness_kn_m
    for value in (a, b, c, d):
        _finite(value, "stiffness")
    det = a * d - b * c
    if b != c or a <= 0 or d <= 0 or det <= 0 or not math.isfinite(det):
        raise ValueError("stiffness must be finite symmetric positive definite")
    return ((d * fx - b * fy) / det, (a * fy - c * fx) / det)


def _validated_screen(screen, active_lines):
    """Snapshot an active line's finite nonnegative metrics and sourced input basis."""
    if not isinstance(screen, dict):
        raise ValueError("screen must be a record")
    line_id = screen.get("line_id")
    if not isinstance(line_id, str) or line_id not in active_lines:
        raise ValueError("comparison requires an active screened line")
    basis = {"line_id": line_id}
    for key in ("offset_m", "top_tension_kn"):
        value = screen.get(key)
        try:
            number = validate.non_negative(f"screen {key}", value)
        except TypeError as exc:
            raise ValueError(str(exc)) from exc
        basis[key] = value if isinstance(value, int) else number
    source = screen.get("source")
    if not isinstance(source, str) or not source.strip():
        raise ValueError("screen source is required")
    basis["source"] = source
    if "inputs" not in screen and "input_manifest" not in screen:
        raise ValueError(
            "screen requires physical inputs or an input manifest reference"
        )
    if "inputs" in screen:
        inputs = screen["inputs"]
        if not isinstance(inputs, dict) or not inputs:
            raise ValueError("screen inputs must be a nonempty physical input record")
        try:
            basis["inputs"] = json.loads(json.dumps(inputs, allow_nan=False))
        except (TypeError, ValueError) as error:
            raise ValueError("screen inputs must be finite JSON data") from error
    if "input_manifest" in screen:
        reference = screen["input_manifest"]
        if not isinstance(reference, str) or not reference.strip():
            raise ValueError("screen input manifest reference must be nonempty")
        basis["input_manifest"] = reference
    return basis


def assess_case(case, result=None, *, capacities_kn=None, limit=None, screen=None):
    """Review supplied peak metrics; PASS refers only to the supplied ratio limit.

    An intact or damaged case names each active line. Ignore outer whitespace
    only when checking that the removed line is inactive. Supplied tensions
    are finite and nonnegative, offsets are two finite components, capacities
    are positive per line and a sourced ratio lies in (0, 1].
    No standard default, dynamic amplification or damaged multiplier is assumed.
    A screen requires line_id, offset_m, top_tension_kn, source, and physical
    inputs or an input_manifest reference. Its tension is matched to line_id.
    Supplied extracted metrics do not establish native-output qualification.
    """
    if (
        not isinstance(case, dict)
        or not isinstance(case.get("condition"), str)
        or case["condition"] not in ("intact", "damaged")
    ):
        raise ValueError("case requires an intact or damaged condition")
    for field in ("case_id", "basis_sha256"):
        if not isinstance(case.get(field), str) or not case[field].strip():
            raise ValueError(f"case requires {field}")
    active = case.get("active_lines")
    if not isinstance(active, (list, tuple)) or not all(
        isinstance(name, str) and name.strip() for name in active
    ):
        raise ValueError("active lines require nonblank line IDs")
    try:
        if capacities_kn is not None:
            if not isinstance(capacities_kn, Mapping) or set(capacities_kn) != set(active):
                raise ValueError("capacities must cover exactly the active lines")
            capacities_kn = {
                name: validate.positive("capacity", value)
                for name, value in capacities_kn.items()
            }
        if limit is not None:
            if not isinstance(limit, dict):
                raise ValueError("limit must be a record with ratio and source")
            ratio = validate.in_range(
                "limit ratio", limit.get("ratio"), 0, 1, low_inclusive=False
            )
            if not isinstance(limit.get("source"), str) or not limit["source"].strip():
                raise ValueError("ratio limit requires a source")
            limit = dict(limit, ratio=ratio)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc
    if result is not None:
        if not isinstance(result, dict):
            raise ValueError("result must be a record")
        required = (
            "basis_sha256",
            "tensions_kn",
            "offset_xy_m",
            "solver_version",
            "source",
        )
        missing = [field for field in required if field not in result]
        if missing:
            raise ValueError(f"result requires {', '.join(missing)}")
        if not isinstance(result["tensions_kn"], dict):
            raise ValueError("tensions_kn must be a line-to-tension record")
    out = {
        "case_id": case["case_id"],
        "status": "NOT_EVALUATED",
        "qualified": False,
        "basis_sha256": case["basis_sha256"],
        "utilisation": None,
        "offset_m": None,
        "offset_difference_pct": None,
        "tension_difference_pct": None,
        "reason": "stored results absent",
        "criterion": copy.deepcopy(limit),
    }
    if screen is not None:
        out["screen"] = _validated_screen(screen, active)
    if result is None:
        return out
    if (
        not isinstance(result["basis_sha256"], str)
        or result["basis_sha256"] != case["basis_sha256"]
    ):
        raise ValueError("case basis digest mismatch")
    for field in ("solver_version", "source"):
        if not isinstance(result.get(field), str) or not result[field].strip():
            raise ValueError(f"{field} is required")
    tensions = result["tensions_kn"]
    if not tensions or set(tensions) != set(active):
        raise ValueError("tensions must cover exactly the active lines")
    try:
        tensions = {
            name: validate.non_negative("tension", value) for name, value in tensions.items()
        }
    except TypeError as exc:
        raise ValueError(str(exc)) from exc
    xy = validate.finite_values("offset_xy_m", result["offset_xy_m"])
    if xy.shape != (2,):
        raise ValueError("offset_xy_m requires two horizontal components")
    out["offset_m"] = math.hypot(*xy)
    out["max_tension_kn"] = max(tensions.values())
    out["solver_version"] = result["solver_version"]
    out["source"] = result["source"]
    out["reason"] = "condition-specific capacity or criterion absent"
    if case["condition"] == "damaged":
        removed = case.get("removed_line")
        if not isinstance(removed, str) or not removed.strip():
            out["reason"] = "damaged line unspecified"
            return out
        if removed.strip() in {name.strip() for name in active}:
            out["reason"] = "removed line still active"
            return out
    if capacities_kn is not None and limit is not None:
        utils = {
            name: tension / capacities_kn[name] / ratio
            for name, tension in tensions.items()
        }
        out.update(
            utilisation=max(utils.values()),
            governing_line=max(utils, key=utils.get),
            peak_mbl_ratio=max(utils.values()) * ratio,
            limit_ratio=ratio,
            capacities_kn=capacities_kn,
            tensions_kn=tensions,
            status="PASS" if within_limit(max(utils.values()), 1) else "FAIL",
            reason="supplied peak/MBL ratio compared with supplied limit",
        )
    if screen is not None:
        basis = out["screen"]
        # Percent difference definition: 100*(stored-screen)/screen.
        for key, actual, expected in (
            ("offset", out["offset_m"], basis["offset_m"]),
            ("tension", tensions[basis["line_id"]], basis["top_tension_kn"]),
        ):
            out[f"{key}_difference_pct"] = (
                100 * (actual - expected) / expected if expected else None
            )
    return out


def _shown_ratio(value, places, limit):
    """Round for display; a value beyond ``limit`` never reads as it (#5438)."""
    if limit is None or not isinstance(value, float):
        return round(value, places)
    return display_round(value, places, limit)


def _presentation_echo(assessment):
    """Round computed metrics for display; preserve input records unrounded."""
    limits = {"utilisation": 1.0, "peak_mbl_ratio": assessment.get("limit_ratio")}
    computed = {
        "utilisation",
        "offset_m",
        "offset_difference_pct",
        "tension_difference_pct",
        "max_tension_kn",
        "peak_mbl_ratio",
    }
    return {
        key: (
            _shown_ratio(value, 1 if key.endswith("_pct") else 3, limits.get(key))
            if key in computed and isinstance(value, float)
            else value
        )
        for key, value in assessment.items()
    }


def render_report(cases, assessments, *, revision, date) -> str:
    """Build standard HTML; absent cases remain visible and unqualified.

    Assessments are keyed by case ID and contain assess_case outputs. A report
    cannot assert full native result acceptance; native readback is a later gate.
    """
    from digitalmodel.reporting._metadata import package_code_edition
    from digitalmodel.reporting.engine import render_html
    from digitalmodel.reporting.provenance import Provenance
    from digitalmodel.reporting.spec import (
        DocumentMeta,
        ReportSpec,
        Section,
        TableBlock,
        TextBlock,
    )

    ids = [case["case_id"] for case in cases]
    if not ids or len(ids) != len(set(ids)):
        raise ValueError("case inventory must be nonempty and unique")
    if set(assessments) - set(ids):
        raise ValueError("assessment references an unknown case")
    versions = {
        v["solver_version"] for v in assessments.values() if "solver_version" in v
    }
    if len(versions) > 1:
        raise ValueError("all stored results must use one solver version")
    rows = []
    provenance = Provenance(
        code_edition=package_code_edition(),
        units_system="SI",
        validated_path="screening",
    )
    for case in cases:
        item = assessments.get(case["case_id"], assess_case(case))
        if item["case_id"] != case["case_id"]:
            raise ValueError("assessment case identity mismatch")
        if item.get("basis_sha256") != case["basis_sha256"]:
            raise ValueError("assessment basis digest mismatch")

        if item["status"] in ("PASS", "FAIL"):
            for field in ("tensions_kn", "capacities_kn"):
                if set(item.get(field, {})) != set(case["active_lines"]):
                    raise ValueError(f"{field} must cover exactly the active lines")

        def fmt(value, places=1, limit=None):
            # A missing value reads "not evaluated" (#5438); a ratio beyond its
            # limit gains digits so it never reads as the limit.
            if value is None:
                return "not evaluated"
            shown = value if limit is None else display_round(value, places, limit)
            while limit is not None and places < 12 and round(value, places) != shown:
                places += 1
            return f"{shown:.{places}f}"

        rows.append(
            [
                case["case_id"],
                item["status"],
                fmt(item.get("peak_mbl_ratio"), 3, item.get("limit_ratio")),
                fmt(item.get("limit_ratio"), 3),
                fmt(item.get("utilisation"), 3, 1.0),
                fmt(item.get("offset_m")),
                fmt(item.get("offset_difference_pct")),
                fmt(item.get("tension_difference_pct")),
                item["reason"],
                (item.get("criterion") or {}).get("source", "Not established"),
            ]
        )
        provenance.add(
            "template",
            case["environment"]["source"],
            digest=case["basis_sha256"],
            description="Template plus case-selection basis; not native input",
        )
        if "source" in item:
            provenance.add(
                "extracted metrics",
                item["source"],
                description="Supplied metrics; native readback not established",
            )
        if "screen" in item:
            screen = item["screen"]
            provenance.add(
                "analytical screen",
                screen["source"],
                description=(
                    f"Analytical screen for {case['case_id']}, line {screen['line_id']}; "
                    "physical input basis retained in the input echo"
                ),
            )
    supplied = sum("solver_version" in item for item in assessments.values())
    spec = ReportSpec(
        document=DocumentMeta(
            number=f"M2426-RPT-001-{revision}",
            revision=revision,
            title="Mooring analysis",
            project="Generic mooring workflow",
            client="Not applicable",
            date=date,
        ),
        provenance=provenance,
        input_echo={
            "cases": cases,
            "assessments": {
                key: _presentation_echo(item) for key, item in assessments.items()
            },
        },
        sections=[
            Section(
                key="summary",
                title="Summary",
                blocks=[
                    TextBlock(
                        markdown=(
                            f"Stored metrics supplied: {supplied} / {len(cases)}. "
                            "Native results qualified: 0. PASS applies only to a supplied "
                            "tension criterion. Vessel offset acceptance is NOT_EVALUATED; "
                            "an allowable offset and governing reference are not established."
                        )
                    )
                ],
            ),
            Section(
                key="revision-history",
                title="Revision history",
                blocks=[
                    TableBlock(
                        title="Issue record",
                        columns=["Revision", "Date", "Change and reason"],
                        rows=[
                            [
                                revision,
                                date,
                                "Offline case assessment issued to expose missing evidence.",
                            ]
                        ],
                    )
                ],
            ),
            Section(
                key="results",
                title="Case results",
                blocks=[
                    TableBlock(
                        title="Supplied metrics and analytical comparisons",
                        columns=[
                            "Case",
                            "Tension criterion",
                            "Peak / MBL [1]",
                            "Limit [1]",
                            "Utilisation [1]",
                            "Offset [m]",
                            "Offset difference [%]",
                            "Tension difference [%]",
                            "Basis / gap",
                            "Criterion source",
                        ],
                        rows=rows,
                    )
                ],
            ),
            Section(
                key="method",
                title="Method and limitations",
                blocks=[
                    TextBlock(
                        markdown=(
                            "Case headings are a proposed enumeration; they are not code-required coverage. "
                            "Template environments are different between arrangements and cannot establish "
                            "a matched benchmark. Catenary screening assumes uniform submerged weight, "
                            "inextensible line and frictionless horizontal touchdown. Linear Kq=F offsets "
                            "exclude yaw and nonlinear redistribution. Percent differences use the screen "
                            "as denominator; tension comparisons use the identified active line. "
                            "Offset comparisons use magnitudes only; direction is not compared. "
                            "The screen source and physical inputs or manifest reference are retained "
                            "in the input echo. A zero screen leaves the difference not established.\n\n"
                            + CATENARY_SOURCE
                            + "\n\n"
                            + LINEAR_SOURCE
                        )
                    )
                ],
            ),
            Section(
                key="next",
                title="Way forward",
                blocks=[
                    TextBlock(
                        markdown=(
                            "Establish common sourced environmental and response inputs, damaged-line "
                            "selection and edition-specific criteria. Resolve platform/component readiness "
                            "under the linked library work before model generation. Generate and validate "
                            "native models, then obtain separately authorized statics/dynamics runs and "
                            "native-output readback on one recorded solver version. Differences require "
                            "matched inputs and an engineering explanation; no benchmark is established."
                        )
                    )
                ],
            ),
        ],
    )
    return render_html(spec)
