#!/usr/bin/env python3
# ABOUTME: GTM Demo 6 — Sacrificial-Anode Cathodic Protection for Offshore Structures
# ABOUTME: Parametric sweep: 3 structures x 4 climates x 3 design lives x 4 coatings = 144 cases
"""
GTM Demo 6: Sacrificial-Anode Cathodic Protection (Jackets & Monopiles)
=======================================================================

Runs a parametric CP screening sweep over offshore structures using the existing
``digitalmodel.cathodic_protection.marine_structure_cp`` module (DNV-RP-B401).
This is a PRESENTATION / SCREENING layer over that backing module — it does NOT
reimplement any DNV-RP-B401 math; every per-zone current demand, total anode
mass, anode count and per-zone anode distribution comes straight from
``marine_structure_current_demand`` and ``anode_distribution``.

Parametric matrix (144 cases)::

  - 3 structure types : 4-leg jacket, monopile, subsea PLET frame
                        (each defines its own exposure-zone area set)
  - 4 climate regions : tropical, subtropical, temperate, arctic
  - 3 design lives    : 15, 25, 40 years
  - 4 coating profiles: bare, good-coating, aged-coating, premium-coating
                        (zone coating-breakdown factors)

For each case the backing module returns:
  - per-zone current demand (initial / mean / final) [A]
  - total anode mass [kg]
  - anode count
  - per-zone anode distribution

Produces:
  - 5 interactive Plotly charts (per-zone current heatmap, anode-mass vs design
    life, climate-region sensitivity, coating-breakdown impact, per-zone anode
    distribution)
  - a per-case ``screening_status`` (SIZED / ERROR) calculation-integrity
    verdict; it is not a design acceptance
  - Branded self-contained HTML report via GTMReportBuilder
  - JSON results file with --from-cache support

Usage::

    cd digitalmodel
    PYTHONPATH=examples/demos/gtm:src PYTHONUNBUFFERED=1 \\
        .venv/bin/python examples/demos/gtm/demo_06_marine_structure_cp.py

    # Reuse cached results (skip the sweep, just rebuild charts + report):
    PYTHONPATH=examples/demos/gtm:src \\
        .venv/bin/python examples/demos/gtm/demo_06_marine_structure_cp.py --from-cache
"""

from __future__ import annotations

import argparse
import json
import logging
import sys
import time
from datetime import datetime, timezone
from pathlib import Path
from typing import Any, Dict, List, Optional, Tuple

# ---------------------------------------------------------------------------
# Imports — graceful handling
# ---------------------------------------------------------------------------
try:
    import pandas as pd
    import plotly.graph_objects as go
    from plotly.subplots import make_subplots
except ImportError as exc:  # pragma: no cover — dependency guard
    print(f"[ERROR] Missing dependency: {exc}")
    print("        Install with: uv pip install pandas plotly")
    sys.exit(1)

# Backing engineering module — DNV-RP-B401 CP design. NOT reimplemented here.
from digitalmodel.cathodic_protection.marine_structure_cp import (
    ClimateRegion,
    ExposureZone,
    StructuralZone,
    anode_distribution,
    marine_structure_current_demand,
)
from digitalmodel.cathodic_protection.b401_tables import edition_source

try:
    from report_template import COLORS, CHART_PALETTE, GTMReportBuilder
except ImportError:  # pragma: no cover — packaged import path fallback
    try:
        from examples.demos.gtm.report_template import (
            COLORS,
            CHART_PALETTE,
            GTMReportBuilder,
        )
    except ImportError as exc:
        print(f"[ERROR] Cannot import report template: {exc}")
        print("        Ensure PYTHONPATH includes 'examples/demos/gtm' directory.")
        sys.exit(1)

# ---------------------------------------------------------------------------
# Logging
# ---------------------------------------------------------------------------
logging.basicConfig(
    level=logging.WARNING,
    format="%(levelname)s | %(name)s | %(message)s",
)
logger = logging.getLogger(__name__)

# ---------------------------------------------------------------------------
# Paths
# ---------------------------------------------------------------------------
SCRIPT_DIR = Path(__file__).resolve().parent
OUTPUT_DIR = SCRIPT_DIR / "output"
RESULTS_DIR = SCRIPT_DIR / "results"
DEMO_ID = "demo_06"
REPORT_NAME = "demo_06_marine_structure_cp_report.html"
RESULTS_NAME = "demo_06_marine_structure_cp_results.json"

# ---------------------------------------------------------------------------
# Anode physical constants (single Al-Zn-In bracelet/stand-off anode, DNV-RP-B401)
# ---------------------------------------------------------------------------
ANODE_NET_MASS_KG = 200.0       # net mass of one anode [kg]
ANODE_CAPACITY_AH_KG = 2000.0   # Al-Zn-In electrochemical capacity [A-h/kg]
UTILIZATION_FACTOR = 0.90       # anode utilisation factor (stand-off geometry)

# ---------------------------------------------------------------------------
# Parametric axes
# ---------------------------------------------------------------------------
DESIGN_LIVES = [15.0, 25.0, 40.0]  # years

CLIMATE_REGIONS = [
    ClimateRegion.TROPICAL,
    ClimateRegion.SUBTROPICAL,
    ClimateRegion.TEMPERATE,
    ClimateRegion.ARCTIC,
]

# Structure types — each gives its own exposure-zone area set [m^2].
# Areas are representative screening values for the named exposure zones
# (the splash zone carries no CP demand in this screening).
STRUCTURES: Dict[str, Dict[str, Any]] = {
    "4-leg jacket": {
        "id": "JKT-4L",
        "label": "4-Leg Steel Jacket (shallow/medium water)",
        "zones": [
            ("splash", ExposureZone.SPLASH, 220.0),
            ("tidal", ExposureZone.TIDAL, 180.0),
            ("submerged", ExposureZone.SUBMERGED, 2400.0),
            ("buried_mudline", ExposureZone.BURIED_MUDLINE, 320.0),
        ],
    },
    "monopile": {
        "id": "MP-XL",
        "label": "XL Monopile (offshore wind foundation)",
        "zones": [
            ("splash", ExposureZone.SPLASH, 120.0),
            ("tidal", ExposureZone.TIDAL, 95.0),
            ("submerged", ExposureZone.SUBMERGED, 760.0),
            ("buried_mudline", ExposureZone.BURIED_MUDLINE, 540.0),
        ],
    },
    "subsea PLET frame": {
        "id": "PLET",
        "label": "Subsea PLET / Manifold Frame",
        "zones": [
            ("submerged", ExposureZone.SUBMERGED, 310.0),
            ("buried_mudline", ExposureZone.BURIED_MUDLINE, 60.0),
        ],
    },
}

# Coating breakdown profiles — coating_breakdown_factor per exposure zone.
# 0 = fully coated (module treats 0 as bare, fc=1.0, so we never pass exactly 0
# for a "coated" zone); 1.0 = fully bare. Submerged/buried zones of an offshore
# structure are frequently left bare and protected by CP alone, so their factor
# stays high even on a coated structure.
COATING_PROFILES: Dict[str, Dict[ExposureZone, float]] = {
    "bare": {
        ExposureZone.SPLASH: 1.0,
        ExposureZone.TIDAL: 1.0,
        ExposureZone.SUBMERGED: 1.0,
        ExposureZone.BURIED_MUDLINE: 1.0,
    },
    "good-coating": {
        ExposureZone.SPLASH: 1.0,
        ExposureZone.TIDAL: 0.40,
        ExposureZone.SUBMERGED: 0.90,
        ExposureZone.BURIED_MUDLINE: 1.0,
    },
    "aged-coating": {
        ExposureZone.SPLASH: 1.0,
        ExposureZone.TIDAL: 0.70,
        ExposureZone.SUBMERGED: 0.95,
        ExposureZone.BURIED_MUDLINE: 1.0,
    },
    "premium-coating": {
        ExposureZone.SPLASH: 1.0,
        ExposureZone.TIDAL: 0.15,
        ExposureZone.SUBMERGED: 0.60,
        ExposureZone.BURIED_MUDLINE: 1.0,
    },
}

# A reference slice used for the heatmap (one structure/climate/life so the
# per-zone current grid is well-defined).
REFERENCE_DESIGN_LIFE = 25.0
REFERENCE_COATING = "good-coating"

# Companion references cited beside the backing module's DNV-RP-B401 edition.
# The B401 edition is never hardcoded: it is read from each result's
# ``standard`` field (issue #2013).
COMPANION_CODES = ["NACE SP0176", "ISO 12473 (2006)"]
BACKING_MODULE = "digitalmodel.cathodic_protection.marine_structure_cp"
SCREENING_SIZED = "SIZED"
SCREENING_ERROR = "ERROR"


# ---------------------------------------------------------------------------
# Build the backing-module zone list for one case
# ---------------------------------------------------------------------------

def build_zones(
    structure_key: str,
    coating_profile: str,
) -> List[StructuralZone]:
    """Build the list of ``StructuralZone`` for one structure + coating profile.

    The coating-breakdown factor per zone comes from the named coating profile.
    These ``StructuralZone`` objects are fed straight into the backing module.
    """
    spec = STRUCTURES[structure_key]
    profile = COATING_PROFILES[coating_profile]
    zones: List[StructuralZone] = []
    for zone_name, exposure, area in spec["zones"]:
        zones.append(
            StructuralZone(
                zone_name=zone_name,
                exposure_zone=exposure,
                surface_area_m2=area,
                coating_breakdown_factor=profile[exposure],
            )
        )
    return zones


# ---------------------------------------------------------------------------
# Single case runner — delegates ALL engineering to marine_structure_cp
# ---------------------------------------------------------------------------

def run_single_case(
    structure_key: str,
    climate: ClimateRegion,
    design_life: float,
    coating_profile: str,
) -> Dict[str, Any]:
    """Run one CP design case via the backing module and shape the result dict."""
    spec = STRUCTURES[structure_key]
    zones = build_zones(structure_key, coating_profile)

    # Engineering call #1: current demand + anode mass + anode count (DNV-RP-B401).
    result = marine_structure_current_demand(
        zones=zones,
        climate_region=climate,
        design_life_years=design_life,
        anode_net_mass_kg=ANODE_NET_MASS_KG,
        anode_capacity_Ah_kg=ANODE_CAPACITY_AH_KG,
        utilization_factor=UTILIZATION_FACTOR,
    )

    # Engineering call #2: per-zone anode distribution (proportional to demand).
    distribution = anode_distribution(
        zones=zones,
        total_anodes=result.number_of_anodes,
        climate_region=climate,
    )

    return {
        "structure": structure_key,
        "structure_id": spec["id"],
        "structure_label": spec["label"],
        "climate_region": climate.value,
        "design_life_years": design_life,
        "coating_profile": coating_profile,
        "total_initial_current_A": result.total_initial_current_A,
        "total_mean_current_A": result.total_mean_current_A,
        "total_final_current_A": result.total_final_current_A,
        "total_anode_mass_kg": result.total_anode_mass_kg,
        "number_of_anodes": result.number_of_anodes,
        "edition_used": str(result.edition_used),
        "standard": result.standard,
        "zone_details": result.zone_details,
        "anode_distribution": distribution,
    }


# ---------------------------------------------------------------------------
# Calculation-integrity verdict (not a design acceptance)
# ---------------------------------------------------------------------------

def screening_status(result: Dict[str, Any]) -> Tuple[str, List[str]]:
    """Return ``(status, reasons)`` for one case.

    ``SIZED`` means the backing module returned a complete sizing: anode mass
    above zero, at least one anode, a zone detail for every exposure zone of
    the structure, and an anode-distribution entry for every zone that is a
    whole count of zero or more, no zone the structure does not have, the
    counts totalling the anode count (a null or missing count is ERROR, a real
    zero is not). It checks that the
    calculation completed; it applies no engineering acceptance limit, because
    the backing module defines none.
    """
    if "error" in result:
        return SCREENING_ERROR, [f"case raised: {result['error']}"]
    reasons: List[str] = []
    if not result.get("total_anode_mass_kg", 0) > 0:
        reasons.append("total anode mass is not above zero")
    if not result.get("number_of_anodes", 0) >= 1:
        reasons.append("anode count is below one")
    spec = STRUCTURES.get(result.get("structure"))
    expected = {z[0] for z in spec["zones"]} if spec else set()
    if not spec:
        reasons.append(f"unknown structure {result.get('structure')!r}")
    detailed = {zd.get("zone_name") for zd in result.get("zone_details", [])}
    if expected - detailed:
        reasons.append(f"zone details missing for {sorted(expected - detailed)}")
    distribution = result.get("anode_distribution") or {}
    distributed = set(distribution)
    if expected - distributed:
        reasons.append(f"anode distribution missing for {sorted(expected - distributed)}")
    # A zone the structure does not have would be plotted but not checked (#5744 round 6).
    if spec and distributed - expected:
        reasons.append(f"anode distribution has unexpected zones {sorted(distributed - expected)}")
    # A zone key with a null or non-whole count is not a sizing (#5744 round 5).
    unusable = sorted(z for z in expected & distributed if not _is_count(distribution[z]))
    if unusable:
        reasons.append(f"anode distribution count not a whole number >= 0 for {unusable}")
    elif not (expected - distributed):
        counts = [distribution[z] for z in expected]
        if sum(counts) != result.get("number_of_anodes"):
            reasons.append(
                f"anode distribution totals {sum(counts)}, not the "
                f"{result.get('number_of_anodes')} anodes sized"
            )
    return (SCREENING_ERROR if reasons else SCREENING_SIZED), reasons


def _is_count(value: Any) -> bool:
    """True for a whole anode count of zero or more (JSON null and floats are not)."""
    return isinstance(value, int) and not isinstance(value, bool) and value >= 0


def is_sized(result: Dict[str, Any]) -> bool:
    """True when the case passes the screening check, recomputed from its values."""
    return screening_status(result)[0] == SCREENING_SIZED


def life_value(life: Any) -> Any:
    """A design life as saved and shown: whole years as int, fractional kept (#5744 round 5)."""
    life = float(life)
    return int(life) if life.is_integer() else life


def attach_screening_status(all_results: List[Dict[str, Any]]) -> None:
    """Set ``screening_status`` and ``screening_reasons`` on every result."""
    for r in all_results:
        r["screening_status"], r["screening_reasons"] = screening_status(r)


def screening_rollup(all_results: List[Dict[str, Any]]) -> Dict[str, int]:
    """Count results per screening status."""
    counts = {SCREENING_SIZED: 0, SCREENING_ERROR: 0}
    for r in all_results:
        counts[r.get("screening_status", SCREENING_ERROR)] += 1
    return counts


def governing_standard(all_results: List[Dict[str, Any]]) -> str:
    """The B401 edition string the backing module reported.

    Every successful case must report the same edition; there is no hardcoded
    fallback year, so a report cannot name an edition the module did not use.
    """
    standards = {r["standard"] for r in all_results if "error" not in r}
    if len(standards) != 1:
        raise ValueError(
            f"expected one DNV-RP-B401 edition across results, got {sorted(standards)}"
        )
    return standards.pop()


def b401_references(all_results: List[Dict[str, Any]]) -> Dict[str, str]:
    """Design-current-density references in the numbering of the edition used.

    Initial and final densities are in the edition's table 1 of the design
    section, mean densities in its table 2 and buried surfaces in its buried
    clause (May 2021: Tables 8-1 and 8-2 and [3.3.8]). The labels come from
    the backing module's edition source, and every citation stored on a zone
    detail must be one of them, so the report cannot print a table number the
    module did not cite (#5744).
    """
    ok = [r for r in all_results if "error" not in r]
    editions = {str(r.get("edition_used")) for r in ok}
    if len(editions) != 1 or "None" in editions:
        raise ValueError(f"expected one DNV-RP-B401 edition_used, got {sorted(editions)}")
    edition = editions.pop()
    source = edition_source(edition)
    refs = {
        "initial_final": f"Table {source.table_prefix}-1",
        "mean": f"Table {source.table_prefix}-2",
        "buried": source.buried_current_density_section.split(" (", 1)[0],
    }
    allowed = {
        f"{source.revision} {refs['initial_final']}",
        f"{source.revision} {refs['mean']}",
        f"{source.revision} {source.buried_current_density_section}",
    }
    cited = {
        c.split(" ", 1)[1]
        for r in ok for z in r.get("zone_details", []) for c in z.get("citations") or []
    }
    if not cited <= allowed:
        raise ValueError(
            f"zone citations {sorted(cited - allowed)} are not the {edition} "
            f"current-density references {sorted(allowed)}"
        )
    return refs


#: Metadata keys that record the sweep inputs; a cached build echoes these.
INPUT_KEYS = ("structures", "climate_regions", "design_lives_years", "coating_profiles",
              "anode_constants")


def demo_inputs() -> Dict[str, Any]:
    """The sweep axes and anode constants as this script defines them."""
    return {
        "structures": list(STRUCTURES.keys()),
        "climate_regions": [c.value for c in CLIMATE_REGIONS],
        "design_lives_years": list(DESIGN_LIVES),
        "coating_profiles": list(COATING_PROFILES.keys()),
        "anode_constants": {
            "anode_net_mass_kg": ANODE_NET_MASS_KG,
            "anode_capacity_Ah_kg": ANODE_CAPACITY_AH_KG,
            "utilization_factor": UTILIZATION_FACTOR,
        },
    }


#: Metadata keys that record the reference case of the summary table and charts.
REFERENCE_KEYS = ("reference_design_life_years", "reference_coating")


def demo_reference() -> Dict[str, Any]:
    """The reference design life and coating as this script defines them."""
    return {"reference_design_life_years": REFERENCE_DESIGN_LIFE,
            "reference_coating": REFERENCE_COATING}


def cached_reference(metadata: Dict[str, Any], summary: List[Dict[str, Any]],
                     inputs: Dict[str, Any]) -> Tuple[Dict[str, Any], List[str]]:
    """Reference life and coating of a cache, and how they differ from this script's.

    The cached summary table was built at the saved reference, so the report
    labels it, and builds the charts, at that reference. A cache that does not
    record it falls back to the single life and coating of its summary rows,
    else to the script's (named in ``notes``). A reference that is not on the
    cached sweep axes is also named.
    """
    current = demo_reference()
    summary_key = {"reference_design_life_years": "Life (yr)", "reference_coating": "Coating"}
    reference: Dict[str, Any] = {}
    notes: List[str] = []
    for key in REFERENCE_KEYS:
        saved = metadata.get(key)
        if saved is None:
            seen = {row.get(summary_key[key]) for row in summary} - {None}
            if len(seen) == 1:
                saved = seen.pop()
                notes.append(f"{key} not recorded in cache; taken from the cached summary")
            else:
                reference[key] = current[key]
                notes.append(f"{key} not recorded in cache; script value shown")
                continue
        reference[key] = saved
        same = (float(saved) == float(current[key]) if key == "reference_design_life_years"
                else saved == current[key])
        if not same:
            notes.append(f"{key}: cache {saved}, script {current[key]}")
    lives = [float(x) for x in inputs.get("design_lives_years") or []]
    if lives and float(reference["reference_design_life_years"]) not in lives:
        notes.append(f"reference_design_life_years: {reference['reference_design_life_years']} "
                     f"is not on the cached design lives {lives}")
    coatings = list(inputs.get("coating_profiles") or [])
    if coatings and reference["reference_coating"] not in coatings:
        notes.append(f"reference_coating: {reference['reference_coating']} "
                     f"is not on the cached coating profiles {coatings}")
    return reference, notes


def cached_inputs(metadata: Dict[str, Any]) -> Tuple[Dict[str, Any], List[str]]:
    """Inputs saved with a cache, and how they differ from this script's.

    Returns ``(inputs, notes)``. ``inputs`` holds the saved values, falling
    back to the script's own only for a key the cache does not record; each
    such fallback and each saved value that differs from the script is named
    in ``notes``.
    """
    current = demo_inputs()
    inputs: Dict[str, Any] = {}
    notes: List[str] = []
    for key in INPUT_KEYS:
        saved = metadata.get(key)
        if saved is None:
            inputs[key] = current[key]
            notes.append(f"{key} not recorded in cache; script value shown")
            continue
        inputs[key] = saved
        if key == "anode_constants":
            for name, value in current[key].items():
                held = saved.get(name)
                if held is None:
                    notes.append(f"{name} not recorded in cache")
                elif float(held) != float(value):
                    notes.append(f"{name}: cache {_exact(held)}, script {_exact(value)}")
        elif list(saved) != list(current[key]):
            notes.append(f"{key}: cache {saved}, script {current[key]}")
    return inputs, notes


# ---------------------------------------------------------------------------
# Parametric sweep
# ---------------------------------------------------------------------------

def run_parametric_sweep() -> List[Dict[str, Any]]:
    """Run the full sweep: structures x climates x design lives x coatings."""
    total = (
        len(STRUCTURES) * len(CLIMATE_REGIONS) * len(DESIGN_LIVES) * len(COATING_PROFILES)
    )
    print(f"\n{'='*60}")
    print("  PARAMETRIC SACRIFICIAL-ANODE CP SWEEP (DNV-RP-B401)")
    print(
        f"  {total} cases: {len(STRUCTURES)} structures x {len(CLIMATE_REGIONS)} climates"
        f" x {len(DESIGN_LIVES)} lives x {len(COATING_PROFILES)} coatings"
    )
    print(f"{'='*60}\n")

    all_results: List[Dict[str, Any]] = []
    case_num = 0
    for structure_key in STRUCTURES:
        for climate in CLIMATE_REGIONS:
            for design_life in DESIGN_LIVES:
                for coating in COATING_PROFILES:
                    case_num += 1
                    try:
                        res = run_single_case(structure_key, climate, design_life, coating)
                        all_results.append(res)
                        if case_num % 24 == 0 or case_num == total:
                            print(
                                f"  Case {case_num:3d}/{total} | "
                                f"{structure_key:>17s} | {climate.value:>11s} | "
                                f"life={design_life:g}yr {coating:>15s} | "
                                f"mass={res['total_anode_mass_kg']:>9.1f} kg "
                                f"n={res['number_of_anodes']:>3d}"
                            )
                    except Exception as exc:  # pragma: no cover — defensive
                        logger.warning("Case %d failed: %s", case_num, exc)
                        all_results.append({
                            "structure": structure_key,
                            "climate_region": climate.value,
                            "design_life_years": design_life,
                            "coating_profile": coating,
                            "error": str(exc),
                        })

    attach_screening_status(all_results)
    print(f"\n  Sweep complete: {len(all_results)} results collected")
    return all_results


# ---------------------------------------------------------------------------
# Summary DataFrame
# ---------------------------------------------------------------------------

def build_summary_table(
    all_results: List[Dict[str, Any]],
    ref_life: float = REFERENCE_DESIGN_LIFE,
    ref_coating: str = REFERENCE_COATING,
) -> pd.DataFrame:
    """Summary at the reference design life + coating, one row per structure x climate."""
    rows = []
    for r in all_results:
        if not is_sized(r):
            continue
        if (
            float(r["design_life_years"]) == float(ref_life)
            and r["coating_profile"] == ref_coating
        ):
            rows.append({
                "Structure": r["structure"],
                "Climate": r["climate_region"],
                "Life (yr)": life_value(r["design_life_years"]),
                "Coating": r["coating_profile"],
                "Mean Current (A)": round(r["total_mean_current_A"], 2),
                "Anode Mass (kg)": round(r["total_anode_mass_kg"], 1),
                "Anodes": r["number_of_anodes"],
            })
    df = pd.DataFrame(rows)
    return df


def summary_gaps(all_results: List[Dict[str, Any]], ref_life: float, ref_coating: str,
                 axes: Optional[Dict[str, Any]] = None) -> List[str]:
    """``"structure, climate"`` for each reference case the summary leaves out."""
    axes = _axes(axes)
    return [f"{s}, {c}" for s in axes["structures"] for c in axes["climate_regions"]
            if _find_case(all_results, s, c, ref_life, ref_coating) is None]


# ---------------------------------------------------------------------------
# Chart helpers: plotted axes and missing cases
# ---------------------------------------------------------------------------

#: Text shown for a case that is not in the results, raised an error or fails
#: the screening check. Such a case is plotted as a gap (None), never as zero
#: (#5744 rounds 4 and 5).
UNAVAILABLE = "not available"


def _axes(axes: Optional[Dict[str, Any]]) -> Dict[str, Any]:
    """The sweep axes to plot: those saved with a cache, else this script's."""
    return axes or demo_inputs()


def _find_case(all_results: List[Dict[str, Any]], structure: str, climate: str,
               life: float, coating: str) -> Optional[Dict[str, Any]]:
    """The SIZED result for one case, or None when it is missing or fails screening."""
    for r in all_results:
        if (is_sized(r) and r["structure"] == structure
                and r["climate_region"] == climate
                and float(r["design_life_years"]) == float(life)
                and r["coating_profile"] == coating):
            return r
    return None


def _note_unavailable(fig: go.Figure, missing: List[str]) -> None:
    """Name the cases a chart could not plot, below the plot area."""
    if missing:
        fig.add_annotation(
            text=(f"{UNAVAILABLE.capitalize()} (case missing or errored, or fails the "
                  "screening check): " + "; ".join(missing)),
            xref="paper", yref="paper", x=0, y=-0.25, showarrow=False, align="left",
            font=dict(size=11),
        )


def chart_1_structure(axes: Optional[Dict[str, Any]] = None) -> str:
    """Structure for the Chart 1 heatmap: the 4-leg jacket when on the axes."""
    structures = list(_axes(axes)["structures"])
    return "4-leg jacket" if "4-leg jacket" in structures else structures[0]


def _zone_order(structures: List[str]) -> List[str]:
    """Zone names from the script's structure specs.

    Screening rejects a case whose distribution names any other zone, so every
    plotted case's zones are among these (#5744 round 6).
    """
    order: List[str] = []
    for key in structures:
        for zone_name, _, _ in STRUCTURES.get(key, {}).get("zones", []):
            if zone_name not in order:
                order.append(zone_name)
    return order


# ---------------------------------------------------------------------------
# Chart 1 (HERO): per-zone current-demand heatmap
# ---------------------------------------------------------------------------

def build_chart_1_zone_heatmap(
    all_results: List[Dict[str, Any]],
    ref_life: float = REFERENCE_DESIGN_LIFE,
    ref_coating: str = REFERENCE_COATING,
    axes: Optional[Dict[str, Any]] = None,
) -> go.Figure:
    """Heatmap: zones (Y) x climate region (X), cell = final current demand [A].

    Uses the reference structure (4-leg jacket) at reference life + coating so
    the per-zone grid is well-defined. Climates come from ``axes``; a missing
    case leaves its cells blank and is named below the chart.
    """
    print("\n[Chart 1] Building per-zone current-demand heatmap...")
    axes = _axes(axes)
    ref_structure = chart_1_structure(axes)
    climates = list(axes["climate_regions"])
    cases = [_find_case(all_results, ref_structure, c, ref_life, ref_coating) for c in climates]
    zone_order = _zone_order([ref_structure])
    missing = [f"{ref_structure}, {c}" for c, case in zip(climates, cases) if case is None]

    z_matrix: List[List[Optional[float]]] = []
    text_matrix: List[List[str]] = []
    for zone_name in zone_order:
        z_row: List[Optional[float]] = []
        t_row: List[str] = []
        for case in cases:
            val = None
            if case is not None:
                val = next((zd["final_current_A"] for zd in case["zone_details"]
                            if zd["zone_name"] == zone_name), None)
            z_row.append(None if val is None else round(val, 3))
            t_row.append(UNAVAILABLE if val is None else f"{val:.2f} A")
        z_matrix.append(z_row)
        text_matrix.append(t_row)

    fig = go.Figure(
        go.Heatmap(
            z=z_matrix,
            x=[c.capitalize() for c in climates],
            y=[z.replace("_", " ").title() for z in zone_order],
            text=text_matrix,
            texttemplate="%{text}",
            textfont=dict(size=12),
            colorscale="YlOrRd",
            colorbar=dict(title="Final<br>Current (A)"),
            hovertemplate="Zone: %{y}<br>Climate: %{x}<br>Final current: %{z:.2f} A<extra></extra>",
        )
    )
    fig.update_layout(
        title=dict(
            text=f"Per-Zone Final Current Demand — {ref_structure} "
            f"({ref_coating}, {float(ref_life):g} yr)",
            font=dict(size=18),
        ),
        xaxis_title="Climate Region",
        yaxis_title="Exposure Zone",
        height=450,
    )
    _note_unavailable(fig, missing)
    print("  Done")
    return fig


# ---------------------------------------------------------------------------
# Chart 2: anode mass vs design life (one line per structure)
# ---------------------------------------------------------------------------

def build_chart_2_mass_vs_life(
    all_results: List[Dict[str, Any]],
    ref_life: float = REFERENCE_DESIGN_LIFE,
    ref_coating: str = REFERENCE_COATING,
    axes: Optional[Dict[str, Any]] = None,
) -> go.Figure:
    """X: design life (yr), Y: total anode mass (kg). One line per structure type.

    Reference coating + temperate climate. Structures and lives come from
    ``axes``; a missing case is a gap in its line and is named below the chart.
    """
    print("\n[Chart 2] Building anode mass vs design life...")
    ref_climate = ClimateRegion.TEMPERATE.value
    axes = _axes(axes)
    missing: List[str] = []

    fig = go.Figure()
    for idx, structure_key in enumerate(axes["structures"]):
        lives = []
        masses = []
        for life in axes["design_lives_years"]:
            case = _find_case(all_results, structure_key, ref_climate, life, ref_coating)
            lives.append(float(life))
            masses.append(None if case is None else case["total_anode_mass_kg"])
            if case is None:
                missing.append(f"{structure_key}, {float(life):g} yr")
        fig.add_trace(go.Scatter(
            x=lives,
            y=masses,
            mode="lines+markers",
            name=structure_key,
            line=dict(color=CHART_PALETTE[idx % len(CHART_PALETTE)], width=3),
            marker=dict(size=10),
            hovertemplate=f"{structure_key}<br>Life: %{{x}} yr<br>Mass: %{{y:.0f}} kg<extra></extra>",
        ))

    fig.update_layout(
        title=dict(
            text=f"Total Anode Mass vs Design Life ({ref_climate}, {ref_coating})",
            font=dict(size=18),
        ),
        xaxis_title="Design Life (years)",
        yaxis_title="Total Anode Mass (kg)",
        height=500,
    )
    _note_unavailable(fig, missing)
    print("  Done")
    return fig


# ---------------------------------------------------------------------------
# Chart 3: climate-region sensitivity (grouped bars, mean current)
# ---------------------------------------------------------------------------

def build_chart_3_climate_sensitivity(
    all_results: List[Dict[str, Any]],
    ref_life: float = REFERENCE_DESIGN_LIFE,
    ref_coating: str = REFERENCE_COATING,
    axes: Optional[Dict[str, Any]] = None,
) -> go.Figure:
    """X: climate, Y: total mean current demand (A). Grouped bars per structure.

    Reference life + coating. Structures and climates come from ``axes``; a
    missing case has no bar and is named below the chart.
    """
    print("\n[Chart 3] Building climate-region sensitivity...")
    axes = _axes(axes)
    climates = list(axes["climate_regions"])
    missing: List[str] = []

    fig = go.Figure()
    for idx, structure_key in enumerate(axes["structures"]):
        currents = []
        for climate in climates:
            case = _find_case(all_results, structure_key, climate, ref_life, ref_coating)
            currents.append(None if case is None else case["total_mean_current_A"])
            if case is None:
                missing.append(f"{structure_key}, {climate}")
        fig.add_trace(go.Bar(
            x=[c.capitalize() for c in climates],
            y=currents,
            name=structure_key,
            marker_color=CHART_PALETTE[idx % len(CHART_PALETTE)],
            hovertemplate=f"{structure_key}<br>%{{x}}<br>Mean current: %{{y:.1f}} A<extra></extra>",
        ))

    fig.update_layout(
        title=dict(
            text=f"Climate-Region Sensitivity — Mean Current Demand "
            f"({ref_coating}, {float(ref_life):g} yr)",
            font=dict(size=18),
        ),
        xaxis_title="Climate Region",
        yaxis_title="Total Mean Current Demand (A)",
        barmode="group",
        height=500,
    )
    _note_unavailable(fig, missing)
    print("  Done")
    return fig


# ---------------------------------------------------------------------------
# Chart 4: coating-breakdown impact (grouped bars, anode mass)
# ---------------------------------------------------------------------------

def build_chart_4_coating_impact(
    all_results: List[Dict[str, Any]],
    ref_life: float = REFERENCE_DESIGN_LIFE,
    ref_coating: str = REFERENCE_COATING,
    axes: Optional[Dict[str, Any]] = None,
) -> go.Figure:
    """X: coating profile, Y: total anode mass (kg). Grouped bars per structure.

    Reference life + temperate climate. Structures and coatings come from
    ``axes``; a missing case has no bar and is named below the chart.
    """
    print("\n[Chart 4] Building coating-breakdown impact...")
    ref_climate = ClimateRegion.TEMPERATE.value
    axes = _axes(axes)
    coatings = list(axes["coating_profiles"])
    missing: List[str] = []

    fig = go.Figure()
    for idx, structure_key in enumerate(axes["structures"]):
        masses = []
        for coating in coatings:
            case = _find_case(all_results, structure_key, ref_climate, ref_life, coating)
            masses.append(None if case is None else case["total_anode_mass_kg"])
            if case is None:
                missing.append(f"{structure_key}, {coating}")
        fig.add_trace(go.Bar(
            x=[c.replace("-", " ").title() for c in coatings],
            y=masses,
            name=structure_key,
            marker_color=CHART_PALETTE[idx % len(CHART_PALETTE)],
            hovertemplate=f"{structure_key}<br>%{{x}}<br>Anode mass: %{{y:.0f}} kg<extra></extra>",
        ))

    fig.update_layout(
        title=dict(
            text=f"Coating-Breakdown Impact on Anode Mass "
            f"({ref_climate}, {float(ref_life):g} yr)",
            font=dict(size=18),
        ),
        xaxis_title="Coating Profile",
        yaxis_title="Total Anode Mass (kg)",
        barmode="group",
        height=500,
    )
    _note_unavailable(fig, missing)
    print("  Done")
    return fig


# ---------------------------------------------------------------------------
# Chart 5: per-zone anode distribution (stacked bars, anode count)
# ---------------------------------------------------------------------------

def build_chart_5_anode_distribution(
    all_results: List[Dict[str, Any]],
    ref_life: float = REFERENCE_DESIGN_LIFE,
    ref_coating: str = REFERENCE_COATING,
    axes: Optional[Dict[str, Any]] = None,
) -> go.Figure:
    """X: structure, Y: anode count, stacked by exposure zone.

    Reference life + coating, temperate climate. Counts are the backing
    module's ``anode_distribution`` for each case, zeros included. Structures
    come from ``axes``; a missing case, or a zone its distribution does not
    hold, is plotted as a gap (None), and a missing case is named below the chart.
    """
    print("\n[Chart 5] Building per-zone anode distribution...")
    ref_climate = ClimateRegion.TEMPERATE.value
    structures = list(_axes(axes)["structures"])
    found = [_find_case(all_results, k, ref_climate, ref_life, ref_coating) for k in structures]
    zone_order = _zone_order(structures)
    cases = {k: (None if case is None else case["anode_distribution"])
             for k, case in zip(structures, found)}
    missing = [k for k in structures if cases[k] is None]

    fig = go.Figure()
    for idx, zone_name in enumerate(zone_order):
        fig.add_trace(go.Bar(
            x=structures,
            y=[None if cases[k] is None else cases[k].get(zone_name) for k in structures],
            name=zone_name.replace("_", " ").title(),
            marker_color=CHART_PALETTE[idx % len(CHART_PALETTE)],
            hovertemplate=f"{zone_name}<br>%{{x}}<br>Anodes: %{{y}}<extra></extra>",
        ))
    fig.update_layout(
        title=dict(
            text=f"Anode Distribution by Exposure Zone "
            f"({ref_climate}, {ref_coating}, {float(ref_life):g} yr)",
            font=dict(size=18),
        ),
        xaxis_title="Structure Type",
        yaxis_title="Number of Anodes",
        barmode="stack",
        height=500,
    )
    _note_unavailable(fig, missing)
    print("  Done")
    return fig


# ---------------------------------------------------------------------------
# HTML report
# ---------------------------------------------------------------------------

def build_report(
    fig1: go.Figure,
    fig2: go.Figure,
    fig3: go.Figure,
    fig4: go.Figure,
    summary_df: pd.DataFrame,
    all_results: List[Dict[str, Any]],
    total_cases: int,
    output_path: Optional[Path] = None,
    fig5: Optional[go.Figure] = None,
    provenance: Optional[Dict[str, Any]] = None,
) -> str:
    """Build the branded HTML report mirroring the GTM demo style.

    The summary heading names ``provenance["reference"]`` (the reference life
    and coating the summary and charts were built at), else the script's. The
    subtitle counts the axes in ``provenance["inputs"]`` (the axes a cache was
    saved with, which also drive the charts), else the script's.
    """
    reference = (provenance or {}).get("reference") or demo_reference()
    axes = (provenance or {}).get("inputs") or demo_inputs()
    ref_life = float(reference["reference_design_life_years"])
    ref_coating = reference["reference_coating"]
    print("\n[Report] Building HTML report...")

    standard = governing_standard(all_results)
    refs = b401_references(all_results)
    if fig5 is None:
        fig5 = build_chart_5_anode_distribution(
            all_results, ref_life=ref_life, ref_coating=ref_coating, axes=axes)
    provenance = provenance or {}
    constants = (provenance.get("inputs") or demo_inputs())["anode_constants"]
    anode_mass = float(constants["anode_net_mass_kg"])
    anode_capacity = float(constants["anode_capacity_Ah_kg"])
    utilisation = float(constants["utilization_factor"])

    report = GTMReportBuilder(
        title="Sacrificial-Anode Cathodic Protection — Offshore Structures",
        subtitle=(
            f"{total_cases} parametric CP screening cases across "
            f"{len(axes['structures'])} structure types, "
            f"{len(axes['climate_regions'])} climate regions, "
            f"{len(axes['design_lives_years'])} design lives, and "
            f"{len(axes['coating_profiles'])} coating profiles"
        ),
        demo_id=DEMO_ID,
        case_count=total_cases,
        code_refs=[
            f"{standard} — Cathodic Protection Design (design current densities "
            f"{refs['initial_final']} initial/final and {refs['mean']} mean, buried "
            f"surfaces Sec. {refs['buried']}; anode mass from the mean current "
            "demand, as implemented in the backing module)",
            "NACE SP0176 — Corrosion Control of Submerged Areas of Offshore Steel Structures",
            "ISO 12473 (2006) — General Principles of Cathodic Protection in Seawater",
        ],
        # #2013: the report must draw its charts offline; embed plotly.js.
        plotly_js="inline",
    )

    rollup = screening_rollup(all_results)
    banner_html = f"""
    <p><strong>Screening verdict: {rollup[SCREENING_SIZED]} of {total_cases}
    cases SIZED, {rollup[SCREENING_ERROR]} ERROR.</strong> SIZED records only
    that the backing module returned a complete sizing for the case (anode
    mass above zero, at least one anode, every exposure zone present with a
    whole anode count, the counts totalling the anode count). Charts show only
    SIZED cases; any other case is a gap named below its chart. It is a
    calculation-integrity check, <strong>not a design acceptance</strong>: no
    engineering acceptance limit is applied, and every number below is a
    screening estimate for review by a qualified CP engineer.</p>
    """
    report.add_section("Screening Verdict", banner_html)

    methodology_html = f"""
    <p>This analysis screens sacrificial-anode cathodic-protection (CP) designs
    for offshore structures across a parametric matrix of structure types,
    climate regions, design lives, and coating conditions. Every engineering
    quantity is computed by the <strong>digitalmodel
    <code>marine_structure_cp</code></strong> module implementing
    <strong>DNV-RP-B401</strong> — this report is the screening / presentation
    layer over that module.</p>

    <h3>Zone Current Demand</h3>
    <p>Each structure is decomposed into exposure zones (splash, tidal,
    submerged, buried-mudline). Per-zone current demand uses the DNV-RP-B401
    design current densities for the selected climate region (initial and
    final from {refs['initial_final']}, mean from {refs['mean']}, buried surfaces
    from Sec. {refs['buried']}), scaled by each zone's surface area and
    coating-breakdown factor:
    I<sub>zone</sub> = area &times; f<sub>c</sub> &times; i<sub>c</sub>.
    The splash zone carries no CP current demand in this screening.</p>

    <h3>Anode Mass &amp; Count</h3>
    <p>Total anode mass is sized from the mean current demand over the design
    life (DNV-RP-B401):
    M = (I<sub>mean</sub> &times; life<sub>yr</sub> &times; 8760) &divide;
    (capacity &times; utilisation), with capacity = {_exact(anode_capacity)}
    A&middot;h/kg (Al-Zn-In), utilisation = {_exact(utilisation, 2)}. The anode
    count is M rounded up to whole {_exact(anode_mass)} kg anodes.</p>

    <h3>Anode Distribution</h3>
    <p>Anodes are distributed across the zones in proportion to each zone's
    fraction of the total final (design) current demand.</p>
    """
    report.add_methodology(methodology_html)

    report.add_chart(
        "zone_heatmap",
        fig1,
        title="Chart 1: Per-Zone Final Current Demand",
        subtitle=(
            f"{chart_1_structure(axes)} at the reference coating and design life. Cells show "
            "the DNV-RP-B401 final current demand per exposure zone by climate region."
        ),
    )
    report.add_chart(
        "mass_vs_life",
        fig2,
        title="Chart 2: Anode Mass vs Design Life",
        subtitle="Total sacrificial-anode mass grows ~linearly with design life. One line per structure type.",
    )
    report.add_chart(
        "climate_sensitivity",
        fig3,
        title="Chart 3: Climate-Region Sensitivity",
        subtitle="Mean current demand rises from tropical to arctic (colder, more aggressive seawater).",
    )
    report.add_chart(
        "coating_impact",
        fig4,
        title="Chart 4: Coating-Breakdown Impact",
        subtitle="Better coatings lower the protected bare-area fraction and so the required anode mass.",
    )

    report.add_chart(
        "anode_distribution",
        fig5,
        title="Chart 5: Anode Distribution by Exposure Zone",
        subtitle=(
            "Anode count per exposure zone from the backing module's anode "
            "distribution, temperate climate at the reference coating and life."
        ),
    )

    left_out = summary_gaps(all_results, ref_life, ref_coating, axes)
    report.add_table(
        f"Summary: CP Screening at {ref_life:g}-yr Life, {ref_coating}",
        summary_df,
        subtitle=(
            "Mean current demand, total anode mass, and anode count per structure and "
            "climate region, SIZED cases only."
            + (" Not in the table (missing, or fails the screening check): " + "; ".join(left_out) + "."
               if left_out else "")
        ),
    )

    report.add_live_mode_teaser(analysis_type="this CP screening")

    report.add_section("Provenance and Inputs", _provenance_html(provenance, standard))

    report.add_assumptions([
        f"All engineering computed by digitalmodel.cathodic_protection.marine_structure_cp "
        f"({standard}); this demo does not reimplement DNV-RP-B401 math",
        f"Per-zone design current densities from {standard} {refs['initial_final']} "
        f"(initial/final) and {refs['mean']} (mean), buried surfaces Sec. {refs['buried']}, "
        "selected by exposure zone and climate region",
        "Splash zone carries no CP current demand in this screening; corrosion there is managed by "
        "coatings + a corrosion allowance, outside the anode sizing",
        f"Single anode net mass = {_exact(anode_mass)} kg, electrochemical capacity = "
        f"{_exact(anode_capacity)} A-h/kg (Al-Zn-In), utilisation factor = {_exact(utilisation, 2)}",
        "Structure exposure-zone surface areas are representative screening values for the named "
        "structure types (4-leg jacket, XL monopile, subsea PLET frame), not project-specific takeoffs",
        "Coating-breakdown factors per zone are representative profiles (bare / good / aged / premium); "
        "submerged & buried zones are commonly left bare and protected by CP alone",
        "Anode count = total mass rounded up to whole anodes; anode distribution is proportional to "
        "each zone's share of the final (design) current demand",
        "Anode resistance / individual anode current output (Dwight's equation) and electrolyte "
        "resistivity-vs-temperature effects are not included in this screening sizing",
        "All outputs are preliminary screening estimates requiring review by a qualified CP engineer",
    ])

    if output_path is None:
        OUTPUT_DIR.mkdir(parents=True, exist_ok=True)
        output_path = OUTPUT_DIR / REPORT_NAME
    else:
        output_path = Path(output_path)
        output_path.parent.mkdir(parents=True, exist_ok=True)
    html = report.build(output_path)
    print(f"  Report saved to: {output_path}")
    return html


def _exact(value: Any, places: int = 0) -> str:
    """Anode constant as text: ``places`` decimals if exact, else every saved digit.

    200.0 -> "200" and 0.9 -> "0.90" (places=2), but 199.5 -> "199.5", never
    "200": the report must show the value the anode count was sized with.
    """
    x = float(value)
    text = f"{x:.{places}f}"
    return text if float(text) == x else repr(x)


def _provenance_html(provenance: Dict[str, Any], standard: str) -> str:
    """Input echo: run mode, cache time, module, edition, axes and constants.

    Axes and constants come from ``provenance["inputs"]`` (the values saved
    with a cache) when present, else from this script. Any difference between
    the two, listed in ``provenance["input_notes"]``, is printed as a warning.
    """
    inputs = provenance.get("inputs") or demo_inputs()
    reference = provenance.get("reference") or demo_reference()
    constants = inputs["anode_constants"]
    notes = list(provenance.get("input_notes") or [])
    rows = [
        ("Run mode", provenance.get("run_mode", "fresh sweep")),
        ("Results generated (UTC)", provenance.get("generated_utc", "not recorded")),
        ("Results file", provenance.get("results_file", RESULTS_NAME)),
        ("Backing module", BACKING_MODULE),
        ("Edition used", standard),
        ("Inputs shown", provenance.get("inputs_source", "this script")),
        ("Structures", ", ".join(inputs["structures"])),
        ("Climate regions", ", ".join(inputs["climate_regions"])),
        ("Design lives (yr)", ", ".join(f"{float(x):g}" for x in inputs["design_lives_years"])),
        ("Coating profiles", ", ".join(inputs["coating_profiles"])),
        ("Anode net mass (kg)", _exact(constants['anode_net_mass_kg'])),
        ("Anode capacity (A-h/kg)", _exact(constants['anode_capacity_Ah_kg'])),
        ("Utilisation factor", _exact(constants['utilization_factor'], 2)),
        ("Reference design life (yr)", f"{float(reference['reference_design_life_years']):g}"),
        ("Reference coating", reference["reference_coating"]),
        ("Input check", "; ".join(notes) if notes else "no difference from this script"),
    ]
    body = "".join(f"<tr><th>{k}</th><td>{v}</td></tr>" for k, v in rows)
    warning = (
        "<p><strong>Input mismatch:</strong> the cached results were not produced "
        "with this script's inputs. The values above are the cached ones; rerun "
        "without --from-cache to rebuild them.</p>"
        if any(":" in n for n in notes) else ""
    )
    return (
        f'<table class="provenance">{body}</table>'
        "<p>Table: run provenance and input echo for this report.</p>"
        f"{warning}"
    )


# ---------------------------------------------------------------------------
# JSON cache
# ---------------------------------------------------------------------------

def build_metadata(
    all_results: List[Dict[str, Any]], generated_utc: Optional[str] = None
) -> Dict[str, Any]:
    """Reviewable metadata block for the results JSON."""
    standard = governing_standard(all_results)
    return {
        "demo": "GTM Demo 6: Sacrificial-Anode Cathodic Protection for Offshore Structures",
        "total_cases": len(all_results),
        "structures": list(STRUCTURES.keys()),
        "climate_regions": [c.value for c in CLIMATE_REGIONS],
        "design_lives_years": DESIGN_LIVES,
        "coating_profiles": list(COATING_PROFILES.keys()),
        "reference_design_life_years": REFERENCE_DESIGN_LIFE,
        "reference_coating": REFERENCE_COATING,
        "anode_constants": {
            "anode_net_mass_kg": ANODE_NET_MASS_KG,
            "anode_capacity_Ah_kg": ANODE_CAPACITY_AH_KG,
            "utilization_factor": UTILIZATION_FACTOR,
        },
        "standard": standard,
        "backing_module": BACKING_MODULE,
        "codes": [standard, *COMPANION_CODES],
        "generated_utc": generated_utc,
        "screening_status_counts": screening_rollup(all_results),
        "screening_status_note": (
            "SIZED is a calculation-integrity verdict (mass > 0, anodes >= 1, "
            "all zones present); it is not a design acceptance"
        ),
    }


def save_json_results(
    all_results: List[Dict[str, Any]],
    summary_df: pd.DataFrame,
    results_path: Optional[Path] = None,
    generated_utc: Optional[str] = None,
) -> Path:
    """Save results JSON for --from-cache reuse."""
    if results_path is None:
        RESULTS_DIR.mkdir(parents=True, exist_ok=True)
        results_path = RESULTS_DIR / RESULTS_NAME
    else:
        results_path = Path(results_path)
        results_path.parent.mkdir(parents=True, exist_ok=True)

    json_output = {
        "metadata": build_metadata(all_results, generated_utc),
        "summary": summary_df.to_dict(orient="records"),
        "results": all_results,
    }
    with open(results_path, "w") as f:
        json.dump(json_output, f, indent=2, default=str)
    print(f"  Results saved to: {results_path}")
    return results_path


# ---------------------------------------------------------------------------
# Pipeline (importable for the smoke test)
# ---------------------------------------------------------------------------

def run_pipeline(
    from_cache: bool = False,
    output_path: Optional[Path] = None,
    results_path: Optional[Path] = None,
) -> Tuple[List[Dict[str, Any]], Path, Path]:
    """Run the full demo pipeline. Returns (all_results, report_path, results_path).

    When ``from_cache`` is True the sweep is skipped and results are reloaded
    from ``results_path`` (defaults to the committed results JSON).
    """
    if results_path is None:
        RESULTS_DIR.mkdir(parents=True, exist_ok=True)
        results_path = RESULTS_DIR / RESULTS_NAME
    else:
        results_path = Path(results_path)

    if from_cache:
        print("\n[2/5] Loading cached results...")
        with open(results_path, "r") as f:
            data = json.load(f)
        all_results = data["results"]
        # Older caches predate the verdict; recompute it from the cached values.
        attach_screening_status(all_results)
        metadata = data.get("metadata", {})
        generated_utc = metadata.get("generated_utc")
        inputs, input_notes = cached_inputs(metadata)
        reference, reference_notes = cached_reference(metadata, data["summary"], inputs)
        input_notes = input_notes + reference_notes
        # #5744 round 6: rebuild the summary from the screened results at the
        # saved reference; the cached rows are never shown, so a case that now
        # fails screening (or an old truncated life label) cannot survive.
        summary_df = build_summary_table(
            all_results, ref_life=float(reference["reference_design_life_years"]),
            ref_coating=reference["reference_coating"])
        provenance = {
            "run_mode": "rebuilt from cache (--from-cache); sweep not re-run",
            "generated_utc": generated_utc or "not recorded in cache",
            "inputs": inputs,
            "input_notes": input_notes,
            "inputs_source": "saved with the cached results",
            "reference": reference,
        }
        print(f"  Loaded {len(all_results)} cached results from {results_path}")
    else:
        print("\n[2/5] Running parametric sweep...")
        all_results = run_parametric_sweep()
        summary_df = build_summary_table(
            all_results, ref_life=REFERENCE_DESIGN_LIFE, ref_coating=REFERENCE_COATING)
        generated_utc = datetime.now(timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")
        provenance = {"run_mode": "fresh sweep", "generated_utc": generated_utc,
                      "inputs": demo_inputs(), "input_notes": [],
                      "inputs_source": "this script", "reference": demo_reference()}
    provenance["results_file"] = Path(results_path).name

    total_cases = len(all_results)

    print("\n[3/5] Building charts...")
    ref = provenance["reference"]
    # #5744 round 4: plot the axes the results were saved with, not the script's.
    ref_args = dict(ref_life=float(ref["reference_design_life_years"]),
                    ref_coating=ref["reference_coating"], axes=provenance["inputs"])
    fig1 = build_chart_1_zone_heatmap(all_results, **ref_args)
    fig2 = build_chart_2_mass_vs_life(all_results, **ref_args)
    fig3 = build_chart_3_climate_sensitivity(all_results, **ref_args)
    fig4 = build_chart_4_coating_impact(all_results, **ref_args)
    fig5 = build_chart_5_anode_distribution(all_results, **ref_args)

    print("\n[4/5] Building HTML report...")
    report_path = (
        Path(output_path) if output_path is not None else OUTPUT_DIR / REPORT_NAME
    )
    build_report(
        fig1, fig2, fig3, fig4, summary_df, all_results, total_cases,
        output_path=report_path, fig5=fig5, provenance=provenance,
    )

    if not from_cache:
        print("\n[5/5] Saving JSON results...")
        save_json_results(
            all_results, summary_df, results_path=results_path,
            generated_utc=generated_utc,
        )
    else:
        print("\n[5/5] Skipping JSON save (loaded from cache)")

    return all_results, report_path, results_path


# ---------------------------------------------------------------------------
# Main
# ---------------------------------------------------------------------------

def main() -> None:
    parser = argparse.ArgumentParser(
        description="GTM Demo 6: Sacrificial-Anode Cathodic Protection for Offshore Structures",
    )
    parser.add_argument(
        "--from-cache",
        action="store_true",
        help="Skip the sweep and reload results from the cached JSON",
    )
    args = parser.parse_args()

    start_time = time.time()
    print("=" * 60)
    print("  GTM Demo 6: Sacrificial-Anode Cathodic Protection")
    print("=" * 60)
    print("\n[1/5] Configuring sweep...")

    all_results, report_path, results_path = run_pipeline(from_cache=args.from_cache)

    elapsed = time.time() - start_time
    print("\nComplete!")
    print("=" * 60)
    print(f"  Total cases analysed:  {len(all_results)}")
    print(f"  HTML report:           {report_path}")
    print(f"  JSON results:          {results_path}")
    print(f"  Time elapsed:          {elapsed:.1f} seconds")
    print("=" * 60)


if __name__ == "__main__":
    main()
