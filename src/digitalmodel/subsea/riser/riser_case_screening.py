"""Riser configuration screening across multiple load cases and design codes.

# ABOUTME: Iterate operating/extreme/survival/accidental riser load cases.
# ABOUTME: Run the selected registered code per case and rank the governing case.

Each load case carries its own pressures, bending moment, effective tension and
limit-state category. For every case the registered design-code strategy is run
(API STD 2RD by default); the governing check is picked and the max
utilisation is reported. Cases are then ranked by max utilisation so
the governing load case for the riser configuration is the first row.

Deterministic and unit-consistent (SI: metres, Pascals, Newtons, N*m). No random
sampling, no synthetic placeholders -- every number traces to a declared input.
"""
from __future__ import annotations

import logging
import json
import math
from dataclasses import asdict, dataclass, field
from datetime import datetime, timezone
from hashlib import sha256
from pathlib import Path
from typing import Dict, List, Optional

from digitalmodel import __version__
from digitalmodel.reporting.provenance import Provenance
from digitalmodel.structural.analysis.wall_thickness import (
    DesignCode,
    DesignFactors,
    DesignLoads,
    PipeGeometry,
    PipeMaterial,
    SafetyClass,
)
from digitalmodel.structural.analysis.wall_thickness_codes import CODE_REGISTRY
from digitalmodel.common.validate import real
from digitalmodel.common.limits import display_round, within_limit

logger = logging.getLogger(__name__)


@dataclass
class RiserLoadCase:
    """A single riser design load case (SI units)."""

    name: str
    category: str  # operating | extreme | survival | accidental
    internal_pressure: float = 0.0  # Pa
    external_pressure: float = 0.0  # Pa
    bending_moment: float = 0.0     # N*m
    effective_tension: float = 0.0  # N

    def to_loads(self) -> DesignLoads:
        return DesignLoads(
            internal_pressure=self.internal_pressure,
            external_pressure=self.external_pressure,
            bending_moment=self.bending_moment,
            effective_tension=self.effective_tension,
        )


@dataclass
class CaseScreenResult:
    """Screening result for a single load case."""

    name: str
    category: str
    checks: Dict[str, float] = field(default_factory=dict)
    details: Dict[str, Dict[str, object]] = field(default_factory=dict)
    governing_check: Optional[str] = None
    max_utilisation: float = 0.0
    status: str = "PASS"


def screen_riser_cases(
    geometry: PipeGeometry,
    material: PipeMaterial,
    cases: List[RiserLoadCase],
    code: DesignCode = DesignCode.API_STD_2RD,
    factors: Optional[DesignFactors] = None,
) -> List[CaseScreenResult]:
    """Run the design code over every load case and rank by max utilisation.

    Args:
        geometry: Riser pipe geometry.
        material: Riser pipe material.
        cases: Load cases to screen.
        code: Registered design code (defaults to API STD 2RD).
        factors: Optional design factors (defaults to medium safety class).

    Returns:
        Per-case results sorted by max utilisation, descending (governing first).
    """
    if not cases:
        raise ValueError("At least one load case is required for screening")
    geometry.validate_remaining_wall()
    if factors is None:
        factors = DesignFactors()

    strategy_cls = CODE_REGISTRY.get(code)
    if strategy_cls is None:
        raise ValueError(f"No strategy registered for {code}")
    strategy = strategy_cls()

    results: List[CaseScreenResult] = []
    for case in cases:
        if code == DesignCode.API_RP_2RD and (case.effective_tension != 0 or case.bending_moment != 0):
            raise ValueError(f"{case.name}: API-RP-2RD screening does not evaluate "
                             "effective_tension or bending_moment")
        raw = strategy.run_checks(geometry, material, case.to_loads(), factors)
        checks = {name: util for name, (util, _det) in raw.items()}
        details = {name: det for name, (_util, det) in raw.items()}

        for name, util in checks.items():
            # Positive infinity is the reported failure for an unbounded demand.
            if math.isnan(util) or util == -math.inf:
                raise ValueError(f"{case.name}: invalid {name} utilisation {util}")
        max_util = max(checks.values()) if checks else 0.0
        governing = max(checks, key=checks.get) if checks else None
        status = "PASS" if within_limit(max_util, 1.0) else "FAIL"

        results.append(
            CaseScreenResult(
                name=case.name,
                category=case.category,
                checks=checks,
                details=details,
                governing_check=governing,
                max_utilisation=max_util,
                status=status,
            )
        )
        logger.info(
            "Riser case %s (%s): governing=%s, max_util=%.3f, status=%s",
            case.name, case.category, governing, max_util, status,
        )

    # Stable sort: by max utilisation descending; ties keep input order.
    results.sort(key=lambda r: r.max_utilisation, reverse=True)
    return results


_LOAD_KEYS = ("internal_pressure", "external_pressure", "bending_moment", "effective_tension")
_CASE_KEYS = frozenset(("name", "category", *_LOAD_KEYS))


def _check_load_case_keys(case: dict) -> None:
    """Refuse a load case whose keys would silently become zero loads.

    A misspelled key (``internal_presure``) used to be dropped and the load
    read as 0.0, so a failing case was reported as PASS. A case with none of
    the four loads is refused for the same reason.
    """
    unknown = sorted(set(case) - _CASE_KEYS)
    label = case.get("name", "<unnamed>")
    if unknown:
        raise ValueError(
            f"load case {label!r}: unknown key(s) {', '.join(unknown)}; "
            f"allowed keys are {', '.join(sorted(_CASE_KEYS))}"
        )
    if not any(key in case for key in _LOAD_KEYS):
        raise ValueError(
            f"load case {label!r} gives none of {', '.join(_LOAD_KEYS)}; "
            "a case with no loads is not screened"
        )


def run_riser_screening(cfg: dict) -> dict:
    """Engine router for ``basename: riser_screening``.

    Reads geometry/material/load_cases from cfg, runs the screening, writes a
    calc-note artifact (Markdown + JSON), and stores the ranked results back on
    cfg under ``riser_screening.result``.
    """
    rs = cfg["riser_screening"]
    g = rs["geometry"]
    m = rs["material"]

    geometry = PipeGeometry(**g)
    material = PipeMaterial.from_config(m)
    for c in rs["load_cases"]:
        _check_load_case_keys(c)
    cases = [
        RiserLoadCase(
            name=c["name"],
            category=c.get("category", "operating"),
            internal_pressure=c.get("internal_pressure", 0.0),
            external_pressure=c.get("external_pressure", 0.0),
            bending_moment=c.get("bending_moment", 0.0),
            effective_tension=c.get("effective_tension", 0.0),
        )
        for c in rs["load_cases"]
    ]

    code = DesignCode(rs.get("code", "API-STD-2RD"))
    factors = DesignFactors(safety_class=SafetyClass(rs.get("safety_class", "medium")))
    results = screen_riser_cases(geometry, material, cases, code=code, factors=factors)

    rs["result"] = {
        "code": code.value,
        "governing_case": results[0].name if results else None,
        "governing_check": results[0].governing_check if results else None,
        "max_utilisation": results[0].max_utilisation if results else 0.0,
        "overall_status": (
            "PASS" if all(r.status == "PASS" for r in results) else "FAIL"
        ),
        "cases": [
            {
                "name": r.name,
                "category": r.category,
                "checks": r.checks,
                "details": r.details,
                "governing_check": r.governing_check,
                "max_utilisation": r.max_utilisation,
                "status": r.status,
            }
            for r in results
        ],
    }
    rs["result"]["screening_status"] = rs["result"]["overall_status"].lower()
    cfg["screening_status"] = rs["result"]["screening_status"]
    context = _report_context(geometry, material, cases, code, factors, cfg, results)
    rs["result"].update(context)

    out_dir = Path(
        rs.get("output_dir")
        or cfg.get("Analysis", {}).get("result_folder", "results/riser_screening")
    )
    if not out_dir.is_absolute() and cfg.get("_config_dir_path"):
        out_dir = Path(cfg["_config_dir_path"]) / out_dir
    out_dir.mkdir(parents=True, exist_ok=True)
    label = rs.get("label", "riser_screening")

    note = build_calc_note(geometry, material, code, results, label)
    for title, key in (("Input echo", "input_echo"), ("Provenance", "provenance")):
        note += f"\n## {title}\n"
        if key == "provenance":
            note += ("\nThe provenance timestamp uses file modification time "
                     "(see timestamp_basis), not an execution time or a source "
                     "publication date. It can change after checkout.\n")
        note += f"\n```json\n{json.dumps(context[key], indent=2)}\n```\n"
    (out_dir / f"{label}_calcnote.md").write_text(note, encoding="utf-8")
    (out_dir / f"{label}_results.json").write_text(
        json.dumps(_json_safe(rs["result"]), indent=2, allow_nan=False), encoding="utf-8"
    )
    logger.info("Riser screening calc note written to %s", out_dir)

    return cfg


def _json_safe(value):
    """Encode non-finite report numbers as named strings; keep results numeric."""
    if isinstance(value, float) and not math.isfinite(value):
        if math.isnan(value):
            return "NaN"
        return "Infinity" if value > 0 else "-Infinity"
    if isinstance(value, dict):
        return {key: _json_safe(item) for key, item in value.items()}
    if isinstance(value, (list, tuple)):
        return [_json_safe(item) for item in value]
    return value


def _report_context(geometry, material, cases, code, factors, cfg, results):
    """Echo resolved SI inputs; timestamp the source snapshot, not execution.

    Input-file modification time is stable across consecutive runs. In-memory
    inputs use the implementation-file modification time, explicitly labelled.
    File locators are reduced to filenames to avoid disclosing local paths.
    """
    rs = cfg["riser_screening"]
    strategy = CODE_REGISTRY[code]()
    factor_keys = {"f_d", "f_c", "gamma_sc", "gamma_m", "gamma_dyn", "alpha_U",
                   "f_0", "alpha_fab", "temperature_derating"}
    applied = {}
    for result in results:
        for name, details in result.details.items():
            applied.setdefault(name, {}).update(
                {key: value for key, value in details.items() if key in factor_keys})
    material_echo = asdict(material)
    material_echo["fabrication_type"] = material.fabrication_type.value
    echo = {
        "geometry": asdict(geometry), "material": material_echo,
        "load_cases": [asdict(case) for case in cases], "code": code.value,
        "factors": {"safety_class": factors.safety_class.value,
                    "strategy": getattr(strategy, "get_factors", lambda: {})(),
                    "applied": applied},
    }
    input_file = cfg.get("_config_file_path")
    source = Path(input_file) if input_file else Path(__file__)
    timestamp = datetime.fromtimestamp(source.stat().st_mtime, timezone.utc).isoformat()
    provenance = Provenance(
        code_edition=f"digitalmodel {__version__}; {code.value}",
        units_system="SI: m, Pa, N, N*m",
        validated_path="screening",
    )
    if input_file:
        provenance.add("file", source.name, digest="sha256:" + sha256(source.read_bytes()).hexdigest(),
                       retrieved_at=timestamp, description="Screening input file snapshot")
    provenance.add(
        "configuration", rs.get("label", "riser_screening"),
        digest="sha256:" + sha256(json.dumps(
            echo, sort_keys=True, separators=(",", ":"), ensure_ascii=False,
            allow_nan=False).encode()).hexdigest(),
        retrieved_at=timestamp, description="Resolved screening inputs, including defaults",
    )
    return {"input_echo": echo, "provenance": {
        **provenance.require().model_dump(), "package_version": __version__,
        "timestamp_basis": ("input file modification time (UTC)" if input_file
                            else "implementation file modification time (UTC)"),
        "units": "SI: m, Pa, N, N*m; utilisation and factors dimensionless",
    }}


def _util_text(result, value=None) -> str:
    """Utilisation to 0.001; above 1 it never reads "1.000" (#5438)."""
    if not result.checks:
        return "not evaluated"
    value = result.max_utilisation if value is None else value
    if not math.isfinite(value):
        return f"{value:.3f}"
    places = 3
    shown = display_round(value, places, 1.0)
    while places < 12 and round(value, places) != shown:
        places += 1
    return f"{shown:.{places}f}"


def build_calc_note(
    geometry: PipeGeometry,
    material: PipeMaterial,
    code: DesignCode,
    results: List[CaseScreenResult],
    label: str,
) -> str:
    """Build a Markdown calc note: per-case utilisation table + ranking."""
    if not results:
        raise ValueError("The screening note requires at least one case result")
    od_mm = geometry.outer_diameter * 1000
    wt_mm = geometry.wall_thickness * 1000
    ca_mm = geometry.corrosion_allowance * 1000

    lines: List[str] = []
    check_names = CODE_REGISTRY[code].check_names
    lines.append(f"# Riser Configuration Screening - {label}")
    lines.append("")
    lines.append(f"**Design code:** {code.value} ({', '.join(check_names)})")
    # A case without checks is not evaluated; its placeholder utilisation 0
    # and PASS are never shown (#5438).
    # Different categories can share a case name. Keep the verdict on its row.
    shown_status = []
    for result in results:
        if not result.checks or result.status not in ("PASS", "FAIL"):
            shown_status.append("NOT EVALUATED")
            continue
        # Burst can be signed under external pressure. Method 1 combined demand cannot.
        for name, raw in [*result.checks.items(), ("maximum", result.max_utilisation)]:
            value = real("utilisation", raw)
            invalid = math.isnan(value) or value == -math.inf or (name == "combined" and value < 0)
            if invalid or (result.status == "PASS" and not within_limit(value, 1.0)):
                raise ValueError(f"{result.name}: invalid utilisation {value} for {result.status}")
        shown_status.append(result.status)
    statuses = set(shown_status)
    overall = ("FAIL" if "FAIL" in statuses
               else "NOT EVALUATED" if "NOT EVALUATED" in statuses else "PASS")
    lines.append(f"**Overall status:** {overall}")
    lines.append(f"**screening_status:** {overall.lower()}")
    if results:
        gov = results[0]
        lines.append(
            f"**Governing case:** {gov.name} ({gov.category}) - "
            f"check `{gov.governing_check}`, utilisation {_util_text(gov)}"
        )
    lines.append("")

    lines.append("## Geometry & Material")
    lines.append("")
    lines.append("| Property | Value |")
    lines.append("|---|---|")
    lines.append(f"| Outer diameter | {od_mm:.1f} mm |")
    lines.append(f"| Wall thickness | {wt_mm:.3f} mm |")
    lines.append(f"| Corrosion allowance | {ca_mm:.3f} mm |")
    lines.append(f"| D/t ratio | {geometry.d_over_t:.1f} |")
    lines.append(f"| Grade | {material.grade} |")
    lines.append(f"| SMYS | {material.smys / 1e6:.0f} MPa |")
    lines.append(f"| SMTS | {material.smts / 1e6:.0f} MPa |")
    lines.append("")

    lines.append("## Per-case utilisation (ranked, governing first)")
    lines.append("")
    columns = ["Rank", "Case", "Category"] + [
        name.replace("_", " ").title() for name in check_names
    ] + ["Governing", "Max util", "Status"]
    lines.append("| " + " | ".join(columns) + " |")
    lines.append("|" + "|".join("---" for _ in columns) + "|")
    for i, r in enumerate(results, start=1):
        values = " | ".join(
            _util_text(r, r.checks[name]) if name in r.checks else "not evaluated"
            for name in check_names
        )
        lines.append(
            f"| {i} | {r.name} | {r.category} | {values} | "
            f"{r.governing_check or 'not evaluated'} | {_util_text(r)} | "
            f"{shown_status[i - 1]} |"
        )
    lines.append("")

    if code == DesignCode.DNV_ST_F201:
        lines.extend(_f201_basis(results))
        return "\n".join(lines)
    if code != DesignCode.API_STD_2RD:
        return "\n".join(lines)

    lines.append("## Combined check basis (API STD 2RD Method 1)")
    lines.append("")
    lines.append("Linear moment-tension-pressure interaction:")
    lines.append("")
    lines.append("```")
    lines.append("p_b          = 0.45 * (SMYS + SMTS) * ln(OD / (OD - 2t))")
    lines.append("p_cap        = p_b if p_i >= p_e, otherwise p_c (collapse)")
    lines.append(f"F_d = {CODE_REGISTRY[code].COMBINED_DESIGN_FACTOR:.2f} for this combined check")
    lines.append("pressure_margin = F_d * p_cap - |p_i - p_e|")
    lines.append("F_d_corr     = sqrt(max(pressure_margin / p_cap, 0) * (F_d + |p_i - p_e| / p_cap))")
    lines.append("utilisation  = (|T| / T_y + |M| / M_y) / F_d_corr  if |p_i - p_e| < F_d * p_cap")
    lines.append("             = 0 if T = M = 0, else infinite       if |p_i - p_e| = F_d * p_cap")
    lines.append("             = infinite                            if |p_i - p_e| > F_d * p_cap")
    lines.append("T_y = SMYS * A,   M_y = (pi/4) * SMYS * (D - t)^2 * t")
    lines.append("```")
    lines.append("")
    lines.append("Model basis: API STD 2RD (2013), Section 5 (LRFD). Independent clause verification is not established. "
                 "At the combined pressure limit "
                 "F_d_corr is zero. Above it no "
                 "mechanical load is accepted. For net internal pressure below the "
                 "limit (F_d_corr > 0) the combined check reproduces the legacy "
                 "`APISTD2RDAnalyzer` Method 1 utilisation to a relative 1e-9 in "
                 "the four cross-check cases tested (net pressure 10 to 17 MPa); "
                 "the legacy helper refuses a zero F_d_corr.")
    lines.append("")
    return "\n".join(lines)


def _f201_basis(results):
    """Clause references and the actual strategy factors for the calc note."""
    from digitalmodel.structural.analysis.wall_thickness_codes.dnv_st_f201 import (
        DnvStF201Strategy,
    )

    factors = DnvStF201Strategy().get_factors()
    lines = [
        "## Check basis (DNV-ST-F201 LRFD)", "",
        "DNV-ST-F201 (2021), formerly DNV-OS-F201 (2010), Sec. 5: bursting "
        "limit state and combined loading, clause D. Eqs 5.25-5.26 give "
        "plastic resistances Mk/Tk including the pressure-dependent flow-stress "
        "coefficient alpha_c, capped at 1.2 and recomputed for every load case. "
        "The cap follows the [public F201 combined-loading equations]"
        "(https://www.orcina.com/webhelp/OrcaFlex/Content/html/Codechecks,DNVOSF201.htm).", "",
        f"Factors: {factors}. Combined safety class medium maps to normal.",
        "Moment and tension are design load effects (already factored Md/Td). "
        "gamma_dyn acts on the pressure-containment demand only. Temperature "
        "de-rating is zero because screening inputs carry no temperature.", "",
        "For external overpressure, p_min_internal = internal_pressure; no "
        "separate minimum-pressure input is available. Characteristic collapse "
        "resistance p_c uses DNV-ST-F101 Eq. 5.9, with its default ovality "
        "and the supplied material's fabrication factor. Its plastic pressure "
        "p_p uses characteristic yield f_y = SMYS * alpha_U (Eq. 5.12), "
        "consistent with p_b, Mk and Tk; temperature de-rating is zero. Net pressure above "
        "characteristic burst resistance exceeds the combined criterion's "
        "domain and is reported as a failed check with infinite utilisation. "
        'Results JSON encodes infinity as "Infinity" or "-Infinity"; other '
        'non-finite values also use named strings. Numerical results remain '
        'unchanged in memory.', "",
    ]
    if results:
        combined = results[0].details["combined"]
        burst = results[0].details["pressure_containment"]
        lines.extend([
            f"Applied gamma_sc: burst {burst['gamma_sc']}, combined "
            f"{combined['gamma_sc']}; gamma_m {combined['gamma_m']}.", "",
        ])
    return lines
