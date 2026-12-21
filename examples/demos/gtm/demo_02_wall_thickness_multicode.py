#!/usr/bin/env python3
# ABOUTME: GTM Demo 2 — Pipeline Wall Thickness Multi-Code Comparison
# ABOUTME: Parametric analysis across 6 pipe sizes, 3 codes, 4 pressures with 5 Plotly charts
"""
GTM Demo 2: Pipeline Wall Thickness — Multi-Code Comparison
=============================================================

Runs parametric wall thickness design checks across:
  - 6 pipe sizes (6" to 20")
  - 3 design codes (DNV-ST-F101, API RP 1111, PD 8010-2)
  - 4 internal pressures (10, 15, 20, 25 MPa)
  - 5 lifecycle phases per pipe

Produces:
  - 5 interactive Plotly charts
  - Branded HTML report via GTMReportBuilder
  - JSON results file with --from-cache support

Usage:
    cd digitalmodel
    PYTHONPATH=examples/demos/gtm:src uv run python \\
        examples/demos/gtm/demo_02_wall_thickness_multicode.py

    # Re-generate charts from cached results:
    PYTHONPATH=examples/demos/gtm:src uv run python \\
        examples/demos/gtm/demo_02_wall_thickness_multicode.py --from-cache
"""

from __future__ import annotations

import argparse
import json
import logging
import math
import sys
import time
import warnings
from collections import defaultdict
from html import escape
from pathlib import Path
from typing import Any, Dict, List, Optional, Tuple

# ---------------------------------------------------------------------------
# Imports — graceful handling
# ---------------------------------------------------------------------------
try:
    import numpy as np
    import pandas as pd
    import plotly.graph_objects as go
    from plotly.subplots import make_subplots
except ImportError as exc:
    print(f"[ERROR] Missing dependency: {exc}")
    print("        Install with: uv pip install numpy pandas plotly")
    sys.exit(1)

# Engineering modules — deferred when running from cache
_ENGINEERING_MODULES_LOADED = False

def _load_engineering_modules():
    """Import digitalmodel engineering modules on demand."""
    global _ENGINEERING_MODULES_LOADED
    if _ENGINEERING_MODULES_LOADED:
        return
    # These are injected into module globals so existing functions can use them
    global DesignCode, DesignFactors, DesignLoads, FabricationType
    global PipeGeometry, PipeMaterial, SafetyClass, WallThicknessAnalyzer
    global API_5L_GRADES
    global PhaseAnalysisRunner, PipeDefinition, PipelinePhase
    global create_standard_phases, compute_hydrostatic_pressure
    try:
        from digitalmodel.structural.analysis.wall_thickness import (
            DesignCode as _DesignCode,
            DesignFactors as _DesignFactors,
            DesignLoads as _DesignLoads,
            FabricationType as _FabricationType,
            PipeGeometry as _PipeGeometry,
            PipeMaterial as _PipeMaterial,
            SafetyClass as _SafetyClass,
            WallThicknessAnalyzer as _WallThicknessAnalyzer,
        )
        from digitalmodel.structural.analysis.wall_thickness_parametric import (
            API_5L_GRADES as _API_5L_GRADES,
        )
        from digitalmodel.structural.analysis.wall_thickness_phases import (
            PhaseAnalysisRunner as _PhaseAnalysisRunner,
            PipeDefinition as _PipeDefinition,
            PipelinePhase as _PipelinePhase,
            create_standard_phases as _create_standard_phases,
            compute_hydrostatic_pressure as _compute_hydrostatic_pressure,
        )
        DesignCode = _DesignCode
        DesignFactors = _DesignFactors
        DesignLoads = _DesignLoads
        FabricationType = _FabricationType
        PipeGeometry = _PipeGeometry
        PipeMaterial = _PipeMaterial
        SafetyClass = _SafetyClass
        WallThicknessAnalyzer = _WallThicknessAnalyzer
        API_5L_GRADES = _API_5L_GRADES
        PhaseAnalysisRunner = _PhaseAnalysisRunner
        PipeDefinition = _PipeDefinition
        PipelinePhase = _PipelinePhase
        create_standard_phases = _create_standard_phases
        compute_hydrostatic_pressure = _compute_hydrostatic_pressure
        _ENGINEERING_MODULES_LOADED = True
    except ImportError as exc:
        print(f"[ERROR] Cannot import digitalmodel modules: {exc}")
        print("        Ensure PYTHONPATH includes 'src' directory.")
        sys.exit(1)

try:
    from report_template import GTMReportBuilder, COLORS, CHART_PALETTE
except ImportError:
    try:
        from examples.demos.gtm.report_template import GTMReportBuilder, COLORS, CHART_PALETTE
    except ImportError as exc:
        print(f"[ERROR] Cannot import report template: {exc}")
        print("        Ensure PYTHONPATH includes 'examples/demos/gtm' directory.")
        sys.exit(1)

# Results Store (additive): persists a queryable SQLite + CSV/manifest artifact set
# alongside the legacy JSON/HTML. sqlite3 stdlib only; never alters existing outputs.
try:
    from results_store_demo02 import write_run as _store_write_run
except ImportError:  # pragma: no cover — packaged import path fallback.
    from examples.demos.gtm.results_store_demo02 import write_run as _store_write_run

# ---------------------------------------------------------------------------
# Logging
# ---------------------------------------------------------------------------
logging.basicConfig(
    level=logging.WARNING,
    format="%(levelname)s | %(name)s | %(message)s",
)
logger = logging.getLogger(__name__)

# ---------------------------------------------------------------------------
# Constants
# ---------------------------------------------------------------------------
SCRIPT_DIR = Path(__file__).resolve().parent
DATA_DIR = SCRIPT_DIR / "data"
OUTPUT_DIR = SCRIPT_DIR / "output"
RESULTS_DIR = SCRIPT_DIR / "results"

# Canonical run_id for the committed Baseline reference run in the Results Store.
BASELINE_RUN_ID = "baseline"

# Demo identifier — the per-run report/store partition name (matches results_store_demo02.DEMO_ID).
DEMO_ID = "demo_02"


def validate_run_id(run_id: str) -> str:
    """Validate a run_id is a single safe path segment; return it unchanged if valid.

    A run_id becomes a filesystem directory name under the Results Store
    (<base_dir>/parametric/demo_02/<run_id>/) and the per-run report dir, so it must be a
    single safe path segment: no separators, no "." / ".." traversal, no empty string
    (path-traversal guard). Delegates to the store's regex so both stay in lock-step. Raises
    ValueError with a clean message on rejection.
    """
    try:
        import results_store_demo02 as _rs
    except ImportError:  # pragma: no cover — packaged import path fallback.
        from examples.demos.gtm import results_store_demo02 as _rs
    return _rs._validate_run_id(run_id)

SEAWATER_DENSITY = 1025.0  # kg/m³
GRAVITY = 9.80665  # m/s²
STEEL_DENSITY = 7850.0  # kg/m³

# Parameter matrix
PIPE_SIZES = [
    {"name": '6"',  "od_mm": 168.3, "od_m": 0.1683},
    {"name": '8"',  "od_mm": 219.1, "od_m": 0.2191},
    {"name": '10"', "od_mm": 273.1, "od_m": 0.2731},
    {"name": '12"', "od_mm": 323.9, "od_m": 0.3239},
    {"name": '16"', "od_mm": 406.4, "od_m": 0.4064},
    {"name": '20"', "od_mm": 508.0, "od_m": 0.5080},
]

# CODES and CODE_NAMES are initialised after engineering modules are loaded
# (see _init_code_constants).  In --from-cache mode they are plain strings.
CODES: list = []
CODE_NAMES: dict = {}
CODE_NAME_STRINGS = ["DNV-ST-F101", "API RP 1111", "PD 8010-2"]
CACHE_INTERMEDIATE_KEYS = (
    "lifecycle_phases",
    "min_wall_thickness",
    "weight_penalty",
)


def _cache_has_intermediate_data(cached: Dict[str, Any]) -> bool:
    """Return True when cache contains the intermediate chart data needed for fast regen."""
    return all(cached.get(key) is not None for key in CACHE_INTERMEDIATE_KEYS)


def _init_code_constants():
    """Populate CODES / CODE_NAMES from loaded DesignCode enum."""
    global CODES, CODE_NAMES
    CODES = [DesignCode.DNV_ST_F101, DesignCode.API_RP_1111, DesignCode.PD_8010_2]
    CODE_NAMES = {
        DesignCode.DNV_ST_F101: "DNV-ST-F101",
        DesignCode.API_RP_1111: "API RP 1111",
        DesignCode.PD_8010_2: "PD 8010-2",
    }

INTERNAL_PRESSURES_MPA = [10, 15, 20, 25]
WATER_DEPTH = 500.0  # m
GRADE = "X65"
SMYS = 448e6  # Pa
SMTS = 531e6  # Pa
CORROSION_ALLOWANCE = 0.001  # m (1 mm)

# Baseline-defining result schema (BD-1): every per-case record — both the live (PASS)
# path and the normalized failure path — emits EXACTLY these 14 keys, in this order.
FROZEN_RESULT_KEYS = (
    "pipe_size",
    "od_mm",
    "od_m",
    "wt_mm",
    "wt_m",
    "grade",
    "code",
    "internal_pressure_mpa",
    "external_pressure_mpa",
    "water_depth_m",
    "is_safe",
    "governing_check",
    "max_utilisation",
    "checks",
)

# Path to the committed Baseline Sweep Config (loaded lazily in the recompute path only).
INPUTS_DIR = SCRIPT_DIR / "inputs"
BASELINE_CONFIG_PATH = INPUTS_DIR / "demo_02_wall_thickness.yml"


def _normalize_failure_record(
    ps: Dict[str, Any],
    code_name: str,
    pi_mpa: int,
    pe_pa: float,
    governing: Any = None,
    config: Optional[Any] = None,
) -> Dict[str, Any]:
    """Build a normalized failure record with the SAME 14 FROZEN keys (BD-1).

    The legacy dead path emitted a partial dict with ``"N/A"`` sentinels; this normalizes
    it to the uniform schema, using ``None`` (null) where a value is unavailable. ``code``
    keeps emitting the SPACED display string. This path produces 0 of the 72 Baseline cases.

    When *config* is supplied the grade + water depth come from it; otherwise the module
    constants are used (legacy default).
    """
    grade = config.grade if config is not None else GRADE
    water_depth = config.water_depth_m if config is not None else WATER_DEPTH
    return {
        "pipe_size": ps["name"],
        "od_mm": ps["od_mm"],
        "od_m": ps["od_m"],
        "wt_mm": None,
        "wt_m": None,
        "grade": grade,
        "code": code_name,
        "internal_pressure_mpa": pi_mpa,
        "external_pressure_mpa": round(pe_pa / 1e6, 3),
        "water_depth_m": water_depth,
        "is_safe": None,
        "governing_check": governing,
        "max_utilisation": None,
        "checks": None,
    }

# ---------------------------------------------------------------------------
# Helpers
# ---------------------------------------------------------------------------

def external_pressure_pa(depth: Optional[float] = None, config: Optional[Any] = None) -> float:
    """Hydrostatic pressure at given depth.

    When *config* (a ``ResolvedDemo02Config``) is supplied the water depth + seawater
    density + gravity come from it; otherwise the module constants are used (legacy
    default — byte-identical to today). An explicit *depth* always overrides the depth.
    """
    if config is not None:
        if depth is None:
            depth = config.water_depth_m
        return config.seawater_density_kg_m3 * config.gravity_m_s2 * depth
    if depth is None:
        depth = WATER_DEPTH
    return SEAWATER_DENSITY * GRAVITY * depth


def get_min_wt_from_catalog(od_mm: float, pipe_catalog: list) -> Optional[float]:
    """Get minimum standard WT (in metres) for a given OD from the pipe catalog."""
    for pipe in pipe_catalog:
        if abs(pipe["od_mm"] - od_mm) < 0.5:
            wts = [wt["wt_m"] for wt in pipe["wall_thicknesses"]]
            return min(wts) if wts else None
    return None


def utilisation_color(util: float) -> str:
    """Return hex color for utilisation: green / amber / red."""
    if util < 0.7:
        return COLORS["success"]   # green
    elif util <= 0.9:
        return COLORS["warning"]   # amber
    else:
        return COLORS["danger"]    # red


def config_pipe_sizes(config: Optional[Any] = None) -> List[Dict]:
    """Return the ordered PIPE_SIZES geometry dicts for the sweep.

    The OD geometry table (PIPE_SIZES) is a static reference catalog; *config* selects
    WHICH sizes (and their order) participate, by the ``name`` label. When *config* is
    None all module PIPE_SIZES are used in module order (legacy default).
    """
    if config is None:
        return list(PIPE_SIZES)
    by_name = {ps["name"]: ps for ps in PIPE_SIZES}
    selected: List[Dict] = []
    for name in config.sizes:
        if name not in by_name:
            raise ValueError(
                f"config size {name!r} not in PIPE_SIZES (known: {sorted(by_name)})"
            )
        selected.append(by_name[name])
    return selected


def run_single_analysis(
    od_m: float,
    wt_m: float,
    pi_pa: float,
    pe_pa: float,
    code: DesignCode,
    config: Optional[Any] = None,
) -> Optional[Dict[str, Any]]:
    """Run wall thickness analysis for a single case. Returns result dict or None.

    When *config* (a ``ResolvedDemo02Config``) is supplied, the material grade/SMYS/SMTS,
    corrosion allowance, and safety class come from the resolved config; otherwise the
    module constants are used (legacy default — byte-identical to today).
    """
    corrosion = config.corrosion_allowance_m if config is not None else CORROSION_ALLOWANCE
    grade = config.grade if config is not None else GRADE
    smys = config.smys_pa if config is not None else SMYS
    smts = config.smts_pa if config is not None else SMTS
    safety_class = config.safety_class if config is not None else SafetyClass.MEDIUM
    try:
        geom = PipeGeometry(
            outer_diameter=od_m,
            wall_thickness=wt_m,
            corrosion_allowance=corrosion,
        )
        mat = PipeMaterial(grade=grade, smys=smys, smts=smts)
        loads = DesignLoads(internal_pressure=pi_pa, external_pressure=pe_pa)
        factors = DesignFactors(safety_class=safety_class)
        analyzer = WallThicknessAnalyzer(geom, mat, loads, factors, code)
        result = analyzer.perform_analysis()
        return {
            "is_safe": result.is_safe,
            "governing_check": result.governing_check,
            "max_utilisation": result.max_utilisation,
            "checks": dict(result.checks),
        }
    except Exception as exc:
        logger.warning("Analysis failed for OD=%.4f WT=%.4f code=%s: %s",
                       od_m, wt_m, code.value, exc)
        return None


def find_min_wall_thickness(
    od_m: float,
    pi_pa: float,
    pe_pa: float,
    code: DesignCode,
    wt_min: float = 0.003,
    wt_max: float = 0.060,
    tol: float = 0.0001,
    config: Optional[Any] = None,
) -> Tuple[float, Optional[str]]:
    """Binary search for minimum WT that satisfies all checks (util <= 1.0).

    Returns (min_wt_m, governing_check).

    When *config* (a ``ResolvedDemo02Config``) is supplied its ``find_min_bounds_m`` /
    ``find_min_tol_m`` override the signature defaults and the material/constants are
    threaded into ``run_single_analysis``; otherwise the signature defaults + module
    constants are used (legacy default — byte-identical to today).
    """
    if config is not None:
        wt_min, wt_max = config.find_min_bounds_m
        tol = config.find_min_tol_m
    lo, hi = wt_min, wt_max

    # Check if even max WT fails
    result_max = run_single_analysis(od_m, hi, pi_pa, pe_pa, code, config=config)
    if result_max is None or not result_max["is_safe"]:
        return hi, result_max.get("governing_check") if result_max else "N/A"

    # Check if min WT already passes
    result_min = run_single_analysis(od_m, lo, pi_pa, pe_pa, code, config=config)
    if result_min is not None and result_min["is_safe"]:
        return lo, result_min.get("governing_check")

    # Binary search
    governing = "N/A"
    for _ in range(100):
        mid = (lo + hi) / 2
        if hi - lo < tol:
            break
        result = run_single_analysis(od_m, mid, pi_pa, pe_pa, code, config=config)
        if result is None or not result["is_safe"]:
            lo = mid
            if result:
                governing = result.get("governing_check", "N/A")
        else:
            hi = mid
            governing = result.get("governing_check", "N/A")

    return hi, governing


# ---------------------------------------------------------------------------
# Chart 1: Lifecycle Utilisation (Hero Chart)
# ---------------------------------------------------------------------------

def build_chart_1_lifecycle(
    pipe_catalog: Optional[list] = None,
    cached_lifecycle: Optional[Dict] = None,
    config: Optional[Any] = None,
) -> Tuple[go.Figure, Dict]:
    """Build lifecycle utilisation grouped bar chart with pipe size dropdown.

    Returns (figure, lifecycle_data) so intermediate results can be cached.
    When *cached_lifecycle* is provided, skip engineering calculations.
    When *config* is supplied its sizes/codes/material/depth/design pressure/safety
    class drive the calculation; otherwise the module constants are used (legacy).
    """
    print("\n[Chart 1] Building Lifecycle Utilisation chart...")

    sizes = config_pipe_sizes(config)
    code_names_list = config.codes if config is not None else CODE_NAME_STRINGS

    if cached_lifecycle is not None:
        # Reconstruct all_pipe_data from cache
        # The phase names are those the results hold, in the order they were run.
        phases = list(dict.fromkeys(
            phase
            for code_map in cached_lifecycle.values()
            for phase_utils in code_map.values()
            for phase in phase_utils
        ))
        if not phases:
            raise ValueError("cached lifecycle_phases holds no phase results; recompute with --force")
        all_pipe_data = {}
        for pipe_name, code_map in cached_lifecycle.items():
            all_pipe_data[pipe_name] = {
                "phase_data": code_map,
                "phases": phases,
            }
    else:
        pe = external_pressure_pa(config=config)
        design_pressure = (config.design_pressure_pa if config is not None else 20e6)  # Fixed for lifecycle phases
        grade = config.grade if config is not None else GRADE
        smys = config.smys_pa if config is not None else SMYS
        smts = config.smts_pa if config is not None else SMTS
        corrosion = config.corrosion_allowance_m if config is not None else CORROSION_ALLOWANCE
        water_depth = config.water_depth_m if config is not None else WATER_DEPTH
        safety_class = config.safety_class if config is not None else SafetyClass.MEDIUM
        codes = config.design_codes if config is not None else CODES
        code_display = (
            dict(zip(config.design_codes, config.codes)) if config is not None else CODE_NAMES
        )

        # Pre-compute data for all pipe sizes
        all_pipe_data = {}
        for ps in sizes:
            od_m = ps["od_m"]
            pipe_name = ps["name"]

            # Get a reasonable WT for this pipe (mid-range from catalog)
            wt_m = select_analysis_wt(ps, pipe_catalog)

            pipe_def = PipeDefinition(
                outer_diameter=od_m,
                wall_thickness=wt_m,
                grade=grade,
                smys=smys,
                smts=smts,
                corrosion_allowance=corrosion,
            )

            phases = create_standard_phases(
                water_depth=water_depth,
                design_pressure=design_pressure,
            )

            # Run phase analysis for each code
            phase_data = {}  # {code_name: {phase_name: max_util}}
            for code in codes:
                code_name = code_display[code]
                try:
                    runner = PhaseAnalysisRunner(
                        pipe=pipe_def,
                        phases=phases,
                        codes=[code],
                        safety_class=safety_class,
                    )
                    comparison = runner.run()
                    summary = comparison.summary_dataframe()

                    phase_utils = {}
                    for _, row in summary.iterrows():
                        phase_utils[row["phase"]] = row["max_utilisation"]
                    phase_data[code_name] = phase_utils
                except Exception as exc:
                    logger.warning("Phase analysis failed for %s %s: %s", pipe_name, code_name, exc)
                    phase_data[code_name] = {}

            all_pipe_data[pipe_name] = {
                "phase_data": phase_data,
                "phases": [p.name for p in phases],
            }

    # Build serialisable lifecycle data for caching
    lifecycle_data = {}
    for pipe_name, pdata in all_pipe_data.items():
        lifecycle_data[pipe_name] = pdata["phase_data"]

    # Build figure with dropdown
    fig = go.Figure()

    # Get phase names from first pipe
    first_pipe = list(all_pipe_data.values())[0]
    phase_names = first_pipe["phases"]
    code_colors = {
        cn: CHART_PALETTE[idx % len(CHART_PALETTE)]
        for idx, cn in enumerate(code_names_list)
    }

    # Add traces for ALL pipe sizes (hide non-default ones)
    traces_per_pipe = len(code_names_list)
    default_idx = min(2, len(sizes) - 1)  # default to 10" (index 2) for the baseline 6-size sweep
    default_pipe = sizes[default_idx]["name"]

    for ps in sizes:
        pipe_name = ps["name"]
        pipe_data = all_pipe_data.get(pipe_name, {})
        pd_data = pipe_data.get("phase_data", {})
        visible = (pipe_name == default_pipe)

        for code_name in code_names_list:
            utils = pd_data.get(code_name, {})
            # A phase without a result is a gap. Zero would read as a passed check.
            y_vals = [utils.get(pn) for pn in phase_names]

            fig.add_trace(go.Bar(
                x=phase_names,
                y=y_vals,
                name=code_name,
                marker_color=code_colors.get(code_name, CHART_PALETTE[0]),
                visible=visible,
                legendgroup=code_name,
                showlegend=visible,
                hovertemplate=(
                    f"<b>{code_name}</b><br>"
                    "Phase: %{x}<br>"
                    "Utilisation: %{y:.3f}<extra></extra>"
                ),
            ))

    # Add unity line
    fig.add_hline(y=1.0, line_dash="dash", line_color="red", line_width=2,
                  annotation_text="Unity (1.0)")

    # Build dropdown buttons
    buttons = []
    for i, ps in enumerate(sizes):
        pipe_name = ps["name"]
        visibility = []
        for j, ps2 in enumerate(sizes):
            for _ in code_names_list:
                visibility.append(ps2["name"] == pipe_name)

        # Update showlegend too
        showlegend = []
        for j, ps2 in enumerate(sizes):
            for _ in code_names_list:
                showlegend.append(ps2["name"] == pipe_name)

        buttons.append(dict(
            label=f"{pipe_name} ({ps['od_mm']}mm)",
            method="update",
            args=[
                {"visible": visibility, "showlegend": showlegend},
            ],
        ))

    fig.update_layout(
        title=dict(
            text="Lifecycle Utilisation by Design Code",
            font=dict(size=18),
        ),
        xaxis_title="Lifecycle Phase",
        yaxis_title="Max Utilisation Ratio",
        barmode="group",
        height=550,
        updatemenus=[
            dict(
                type="dropdown",
                direction="down",
                x=0.98,
                xanchor="right",
                y=1.15,
                yanchor="top",
                buttons=buttons,
                showactive=True,
                active=default_idx,  # default to 10" (index 2) for the baseline 6-size sweep
            ),
        ],
        annotations=[
            dict(
                text="Pipe Size:",
                x=0.82, y=1.15,
                xref="paper", yref="paper",
                showarrow=False,
                font=dict(size=13),
            ),
        ],
    )

    print("  ✓ Chart 1 complete")
    return fig, lifecycle_data


# ---------------------------------------------------------------------------
# Chart 2: Min Wall Thickness vs Pipe Size
# ---------------------------------------------------------------------------

def build_chart_2_min_wt(
    cached_min_wt: Optional[Dict] = None,
    config: Optional[Any] = None,
) -> Tuple[go.Figure, Dict]:
    """Build min WT vs pipe size line chart.

    Returns (figure, min_wt_data) so intermediate results can be cached.
    When *cached_min_wt* is provided, skip engineering calculations.
    When *config* is supplied its sizes/codes/design pressure drive the calculation.
    """
    print("\n[Chart 2] Building Min Wall Thickness vs Pipe Size...")

    sizes = config_pipe_sizes(config)
    code_names_list_cfg = config.codes if config is not None else CODE_NAME_STRINGS
    od_values = [ps["od_mm"] for ps in sizes]

    if cached_min_wt is not None:
        # Reconstruct code_results from cache  {pipe_name: {code: wt_mm}}
        code_results = {}
        for code_name in code_names_list_cfg:
            wt_values = []
            for ps in sizes:
                wt_mm = cached_min_wt.get(ps["name"], {}).get(code_name, 0.0)
                wt_values.append(wt_mm)
            code_results[code_name] = wt_values
    else:
        pe = external_pressure_pa(config=config)
        pi = config.design_pressure_pa if config is not None else 20e6  # Fixed design pressure
        codes = config.design_codes if config is not None else CODES
        code_display = (
            dict(zip(config.design_codes, config.codes)) if config is not None else CODE_NAMES
        )

        code_results = {}
        for code_idx, code in enumerate(codes):
            code_name = code_display[code]
            wt_values = []
            for ps in sizes:
                min_wt, _ = find_min_wall_thickness(ps["od_m"], pi, pe, code, config=config)
                wt_values.append(min_wt * 1000)  # Convert to mm
                print(f"  {ps['name']} | {code_name}: min WT = {min_wt*1000:.2f} mm")
            code_results[code_name] = wt_values

    # Build serialisable min_wt data for caching  {pipe_name: {code: wt_mm}}
    min_wt_data: Dict[str, Dict[str, float]] = {}
    for i, ps in enumerate(sizes):
        pipe_wts = {}
        for code_name, wt_list in code_results.items():
            pipe_wts[code_name] = round(wt_list[i], 2)
        min_wt_data[ps["name"]] = pipe_wts

    fig = go.Figure()

    # Add lines for each code
    code_names_list = list(code_results.keys())
    for idx, code_name in enumerate(code_names_list):
        fig.add_trace(go.Scatter(
            x=od_values,
            y=code_results[code_name],
            mode="lines+markers",
            name=code_name,
            line=dict(color=CHART_PALETTE[idx], width=3),
            marker=dict(size=8),
        ))

    # Fill between most and least conservative
    all_wts = [code_results[cn] for cn in code_names_list]
    max_wt = [max(vals) for vals in zip(*all_wts)]
    min_wt = [min(vals) for vals in zip(*all_wts)]

    fig.add_trace(go.Scatter(
        x=od_values + od_values[::-1],
        y=max_wt + min_wt[::-1],
        fill="toself",
        fillcolor="rgba(237,137,54,0.15)",
        line=dict(color="rgba(0,0,0,0)"),
        name="Code Penalty Band",
        showlegend=True,
        hoverinfo="skip",
    ))

    fig.update_layout(
        title=dict(
            text="Minimum Required Wall Thickness vs Pipe Size",
            font=dict(size=18),
        ),
        xaxis_title="Pipe OD (mm)",
        yaxis_title="Minimum Wall Thickness (mm)",
        height=500,
        legend=dict(x=0.02, y=0.98),
    )

    print("  ✓ Chart 2 complete")
    return fig, min_wt_data


# ---------------------------------------------------------------------------
# Chart 3: Utilisation Heatmap
# ---------------------------------------------------------------------------

def build_chart_3_heatmap(
    pipe_catalog: Optional[list] = None,
    cached_results: Optional[List[Dict]] = None,
    config: Optional[Any] = None,
) -> go.Figure:
    """Build 3 side-by-side utilisation heatmaps (one per code).

    When *cached_results* (the parametric sweep list) is provided, extract
    utilisation values from the sweep instead of re-running analyses.
    When *config* is supplied its sizes/codes/pressures drive the grid.
    """
    print("\n[Chart 3] Building Utilisation Heatmaps...")

    sizes = config_pipe_sizes(config)
    code_names_list = config.codes if config is not None else CODE_NAME_STRINGS
    pressures = config.internal_pressures_mpa if config is not None else INTERNAL_PRESSURES_MPA
    design_codes = config.design_codes if config is not None else CODES
    pipe_labels = [ps["name"] for ps in sizes]

    # Custom colorscale: green -> amber -> red
    colorscale = [
        [0.0, "#38a169"],   # green
        [0.35, "#38a169"],
        [0.5, "#d69e2e"],   # amber
        [0.7, "#d69e2e"],
        [0.85, "#e53e3e"],  # red
        [1.0, "#e53e3e"],
    ]

    n_codes = len(code_names_list)
    fig = make_subplots(
        rows=1, cols=n_codes,
        subplot_titles=code_names_list,
        horizontal_spacing=0.08,
    )

    # Build a lookup from cached results if available
    _cache_lookup: Dict[tuple, Dict] = {}
    if cached_results is not None:
        for r in cached_results:
            key = (r.get("pipe_size"), r.get("code"), r.get("internal_pressure_mpa"))
            _cache_lookup[key] = r

    for col_idx, code_name in enumerate(code_names_list, start=1):
        z_matrix = []
        hover_text = []

        for pi_mpa in pressures:
            row_z = []
            row_hover = []
            for ps in sizes:
                if cached_results is not None:
                    r = _cache_lookup.get((ps["name"], code_name, pi_mpa))
                    if r and r.get("max_utilisation") not in (None, "N/A"):
                        util = float(r["max_utilisation"])
                        gov = r.get("governing_check") or "N/A"
                        wt_mm = r.get("wt_mm", 0)
                    else:
                        util = float("nan")
                        gov = "N/A"
                        wt_mm = 0
                else:
                    wt_m = select_analysis_wt(ps, pipe_catalog)
                    wt_mm = wt_m * 1000
                    pe = external_pressure_pa(config=config)
                    result = run_single_analysis(
                        ps["od_m"], wt_m, pi_mpa * 1e6, pe, design_codes[col_idx - 1],
                        config=config,
                    )
                    if result:
                        util = result["max_utilisation"]
                        gov = result["governing_check"] or "N/A"
                    else:
                        util = float("nan")
                        gov = "N/A"

                row_z.append(util)
                row_hover.append(
                    f"Pipe: {ps['name']}<br>"
                    f"P_int: {pi_mpa} MPa<br>"
                    f"WT: {wt_mm:.1f} mm<br>"
                    f"Util: {util:.3f}<br>"
                    f"Gov: {gov}"
                )
            z_matrix.append(row_z)
            hover_text.append(row_hover)

        fig.add_trace(
            go.Heatmap(
                x=pipe_labels,
                y=[f"{p} MPa" for p in pressures],
                z=z_matrix,
                text=hover_text,
                hoverinfo="text",
                colorscale=colorscale,
                zmin=0,
                zmax=2.0,
                showscale=(col_idx == n_codes),
                colorbar=dict(title="Utilisation") if col_idx == n_codes else None,
            ),
            row=1, col=col_idx,
        )

    fig.update_layout(
        title=dict(
            text="Utilisation Heatmap: Pipe Size × Internal Pressure",
            font=dict(size=18),
        ),
        height=450,
        width=1100,
    )

    for col_idx in range(1, n_codes + 1):
        fig.update_xaxes(title_text="Pipe Size", row=1, col=col_idx)
    fig.update_yaxes(title_text="Internal Pressure", row=1, col=1)

    print("  ✓ Chart 3 complete")
    return fig


# ---------------------------------------------------------------------------
# Chart 4: Weight Penalty Bar Chart
# ---------------------------------------------------------------------------

def build_chart_4_weight_penalty(
    cached_weight_penalty: Optional[Dict] = None,
    cached_min_wt: Optional[Dict] = None,
    config: Optional[Any] = None,
) -> Tuple[go.Figure, Dict]:
    """Build dual-axis weight penalty bar chart.

    When *cached_weight_penalty* is provided, use pre-computed values.
    When *cached_min_wt* is provided (but not weight_penalty), derive from
    min WT data without running engineering calculations.
    When *config* is supplied its sizes/codes/design pressure/steel density drive it.
    """
    print("\n[Chart 4] Building Weight Penalty chart...")

    sizes = config_pipe_sizes(config)
    steel_density = config.steel_density_kg_m3 if config is not None else STEEL_DENSITY
    pipe_labels = [ps["name"] for ps in sizes]
    extra_kg_m = []
    extra_pct = []
    most_conservative_codes = []
    least_conservative_codes = []

    if cached_weight_penalty is not None:
        # Use pre-computed weight penalty data
        for ps in sizes:
            pname = ps["name"]
            wp = cached_weight_penalty.get(pname, {})
            extra_kg_m.append(wp.get("delta_kg_m", 0.0))
            extra_pct.append(wp.get("delta_pct", 0.0))
            most_conservative_codes.append(wp.get("most_conservative", "N/A"))
            least_conservative_codes.append(wp.get("least_conservative", "N/A"))
    elif cached_min_wt is not None:
        # Derive from cached min WT values
        for ps in sizes:
            pname = ps["name"]
            wt_by_code = cached_min_wt.get(pname, {})
            # Convert mm -> m
            wt_m_by_code = {k: v / 1000.0 for k, v in wt_by_code.items()}
            wt_values = list(wt_m_by_code.values())
            max_wt = max(wt_values) if wt_values else 0
            min_wt_val = min(wt_values) if wt_values else 0
            delta_wt = max_wt - min_wt_val

            most_code = max(wt_m_by_code, key=wt_m_by_code.get) if wt_m_by_code else "N/A"
            least_code = min(wt_m_by_code, key=wt_m_by_code.get) if wt_m_by_code else "N/A"
            most_conservative_codes.append(most_code)
            least_conservative_codes.append(least_code)

            od = ps["od_m"]
            a_thick = math.pi / 4 * (od**2 - (od - 2 * max_wt)**2)
            a_thin = math.pi / 4 * (od**2 - (od - 2 * min_wt_val)**2)
            delta_mass = (a_thick - a_thin) * steel_density
            pct = (delta_wt / min_wt_val * 100) if min_wt_val > 0 else 0
            extra_kg_m.append(delta_mass)
            extra_pct.append(pct)
    else:
        pe = external_pressure_pa(config=config)
        pi = config.design_pressure_pa if config is not None else 20e6
        codes = config.design_codes if config is not None else CODES
        code_display = (
            dict(zip(config.design_codes, config.codes)) if config is not None else CODE_NAMES
        )

        for ps in sizes:
            wt_by_code = {}
            for code in codes:
                min_wt, _ = find_min_wall_thickness(ps["od_m"], pi, pe, code, config=config)
                wt_by_code[code_display[code]] = min_wt

            wt_values = list(wt_by_code.values())
            max_wt = max(wt_values)
            min_wt = min(wt_values)
            delta_wt = max_wt - min_wt

            # Find which codes are most/least conservative
            most_code = max(wt_by_code, key=wt_by_code.get)
            least_code = min(wt_by_code, key=wt_by_code.get)
            most_conservative_codes.append(most_code)
            least_conservative_codes.append(least_code)

            # Extra steel weight per metre: rho_steel * pi * (OD - t) * t_delta (approx)
            # More precisely: delta in cross-sectional area
            od = ps["od_m"]
            a_thick = math.pi / 4 * (od**2 - (od - 2 * max_wt)**2)
            a_thin = math.pi / 4 * (od**2 - (od - 2 * min_wt)**2)
            delta_mass = (a_thick - a_thin) * steel_density  # kg/m

            pct = (delta_wt / min_wt * 100) if min_wt > 0 else 0

            extra_kg_m.append(delta_mass)
            extra_pct.append(pct)

            print(f"  {ps['name']}: ΔWT={delta_wt*1000:.2f}mm, Δmass={delta_mass:.1f} kg/m, {pct:.1f}%")

    # Find typical annotation data (use 12" pipe — index 3 in the baseline 6-size sweep)
    idx_12 = min(3, len(sizes) - 1)
    pipeline_length_km = 50
    extra_tonnes = extra_kg_m[idx_12] * pipeline_length_km * 1000 / 1000  # tonnes

    fig = make_subplots(specs=[[{"secondary_y": True}]])

    fig.add_trace(
        go.Bar(
            x=pipe_labels,
            y=extra_kg_m,
            name="Extra Steel (kg/m)",
            marker_color=CHART_PALETTE[0],
            hovertemplate="<b>%{x}</b><br>Extra: %{y:.1f} kg/m<extra></extra>",
        ),
        secondary_y=False,
    )

    fig.add_trace(
        go.Scatter(
            x=pipe_labels,
            y=extra_pct,
            mode="lines+markers",
            name="WT Increase (%)",
            line=dict(color=CHART_PALETTE[1], width=3),
            marker=dict(size=8),
            hovertemplate="<b>%{x}</b><br>WT increase: %{y:.1f}%%<extra></extra>",
        ),
        secondary_y=True,
    )

    # Annotation
    most = most_conservative_codes[idx_12]
    least = least_conservative_codes[idx_12]
    fig.add_annotation(
        text=(
            f"On a {pipeline_length_km}km pipeline, choosing {most} over {least}<br>"
            f"costs an extra <b>{extra_tonnes:.0f} tonnes</b> of steel"
        ),
        xref="paper", yref="paper",
        x=0.5, y=-0.22,
        showarrow=False,
        font=dict(size=13, color=COLORS["text"]),
        align="center",
        bgcolor="rgba(237,137,54,0.1)",
        bordercolor=COLORS["accent"],
        borderwidth=1,
        borderpad=8,
    )

    fig.update_layout(
        title=dict(
            text="Weight Penalty: Most vs Least Conservative Code",
            font=dict(size=18),
        ),
        height=500,
        margin=dict(b=120),
    )
    fig.update_yaxes(title_text="Extra Steel Weight (kg/m)", secondary_y=False)
    fig.update_yaxes(title_text="Wall Thickness Increase (%)", secondary_y=True)

    penalty_info = {
        "pipeline_length_km": pipeline_length_km,
        "extra_tonnes_12in": extra_tonnes,
        "most_conservative": most,
        "least_conservative": least,
    }

    # Build serialisable weight penalty data for caching
    weight_penalty_data: Dict[str, Dict] = {}
    for i, ps in enumerate(sizes):
        weight_penalty_data[ps["name"]] = {
            "delta_kg_m": round(extra_kg_m[i], 2),
            "delta_pct": round(extra_pct[i], 1),
            "most_conservative": most_conservative_codes[i],
            "least_conservative": least_conservative_codes[i],
        }

    print("  ✓ Chart 4 complete")
    return fig, penalty_info, weight_penalty_data


# ---------------------------------------------------------------------------
# Chart 5: Governing Limit State Sunburst
# ---------------------------------------------------------------------------

def build_chart_5_sunburst(all_results: List[Dict]) -> go.Figure:
    """Build sunburst chart of governing limit states."""
    print("\n[Chart 5] Building Governing Limit State Sunburst...")

    # Normalize check names for display
    check_display = {
        "pressure_containment": "Pressure Containment",
        "collapse": "Collapse",
        "propagation_buckling": "Propagation Buckling",
        "combined_loading": "Combined Loading",
        "burst": "Pressure Containment",
        "hoop_stress": "Pressure Containment",
        "propagation": "Propagation Buckling",
    }

    # Count governing checks by code
    counts = defaultdict(lambda: defaultdict(int))
    for r in all_results:
        if r.get("governing_check"):
            code_name = r["code"]
            raw_check = r["governing_check"]
            check = check_display.get(raw_check, raw_check.replace("_", " ").title())
            counts[check][code_name] += 1

    # Build sunburst data
    labels = ["All Cases"]
    parents = [""]
    values = [0]
    colors = ["#f7fafc"]

    limit_state_colors = {
        "Pressure Containment": CHART_PALETTE[0],
        "Collapse": CHART_PALETTE[1],
        "Propagation Buckling": CHART_PALETTE[2],
        "Combined Loading": CHART_PALETTE[3],
    }

    total = sum(sum(v.values()) for v in counts.values())

    for check, code_counts in sorted(counts.items()):
        check_total = sum(code_counts.values())
        labels.append(check)
        parents.append("All Cases")
        values.append(check_total)
        colors.append(limit_state_colors.get(check, "#999"))

        for code_name, count in sorted(code_counts.items()):
            labels.append(f"{code_name}")
            parents.append(check)
            values.append(count)
            base_color = limit_state_colors.get(check, "#999")
            colors.append(base_color)

    values[0] = total

    fig = go.Figure(go.Sunburst(
        labels=labels,
        parents=parents,
        values=values,
        marker=dict(colors=colors),
        branchvalues="total",
        hovertemplate="<b>%{label}</b><br>Count: %{value}<br>%{percentRoot:.1%} of total<extra></extra>",
        textinfo="label+percent parent",
        insidetextorientation="radial",
    ))

    fig.update_layout(
        title=dict(
            text="Governing Limit State Distribution",
            font=dict(size=18),
        ),
        height=550,
        width=700,
    )

    print("  ✓ Chart 5 complete")
    return fig


# ---------------------------------------------------------------------------
# Main sweep
# ---------------------------------------------------------------------------

def select_analysis_wt(ps: Dict, pipe_catalog: list) -> float:
    """Select a sensible wall thickness for analysis.
    
    Uses the mid-range standard WT from the catalog — thick enough to be
    relevant for deepwater but not so thick that everything trivially passes.
    """
    for pipe in pipe_catalog:
        if abs(pipe["od_mm"] - ps["od_mm"]) < 0.5:
            wts = sorted([wt["wt_m"] for wt in pipe["wall_thicknesses"]])
            if len(wts) >= 3:
                return wts[len(wts) // 2]  # median WT
            elif wts:
                return wts[-1]  # use thickest if few options
    # No catalog entry matched this size. The pipelines catalog is now client-editable
    # (ADR-0005), so silently fabricating a WT would hide a misconfigured catalog. Fail loud.
    raise ValueError(
        f"no catalog wall thickness for size {ps['name']} (OD {ps['od_mm']}mm) "
        "in the configured pipelines catalog"
    )


def _resolve_sweep_axes(config: Optional[Any]) -> Tuple[List[Dict], List[Any], List[str], List[int]]:
    """Resolve (pipe_size_dicts, design_codes, code_display_names, pressures) for the sweep.

    When *config* is a ``ResolvedDemo02Config`` its axes drive the sweep; otherwise the
    module constants are used (legacy default). In BOTH cases the per-case ``code`` field
    is emitted as the SPACED display string via the demo's ``CODE_NAMES`` map.
    """
    if config is None:
        # Legacy default: module constants. Codes -> display names via CODE_NAMES.
        size_dicts = list(PIPE_SIZES)
        design_codes = list(CODES)
        display_names = [CODE_NAMES[c] for c in design_codes]
        pressures = list(INTERNAL_PRESSURES_MPA)
        return size_dicts, design_codes, display_names, pressures

    # Config-driven: map size labels to the PIPE_SIZES dicts (preserve config order).
    by_name = {ps["name"]: ps for ps in PIPE_SIZES}
    size_dicts = []
    for name in config.sizes:
        if name not in by_name:
            raise ValueError(
                f"sweep config size {name!r} not in PIPE_SIZES "
                f"(known: {sorted(by_name)})"
            )
        size_dicts.append(by_name[name])
    design_codes = list(config.design_codes)
    display_names = list(config.codes)  # SPACED display strings, 1:1 with design_codes
    pressures = list(config.internal_pressures_mpa)
    return size_dicts, design_codes, display_names, pressures


def run_parametric_sweep(
    pipe_catalog: list,
    config: Optional[Any] = None,
) -> Tuple[List[Dict], pd.DataFrame]:
    """Run the full parametric sweep across all cases.

    Iterates the cross-product preserving today's nesting: size (outer) -> code (mid) ->
    pressure (inner), so the 72-case order matches the frozen golden exactly. When *config*
    (a ``ResolvedDemo02Config``) is supplied its axes drive the loop; otherwise the module
    constants are used.
    """
    pe = external_pressure_pa(config=config)
    grade = config.grade if config is not None else GRADE
    water_depth = config.water_depth_m if config is not None else WATER_DEPTH
    size_dicts, design_codes, display_names, pressures = _resolve_sweep_axes(config)
    total_cases = len(size_dicts) * len(design_codes) * len(pressures)

    print(f"\n{'='*60}")
    print(f"  PARAMETRIC WALL THICKNESS SWEEP")
    print(f"  {total_cases} cases: {len(size_dicts)} pipes × {len(design_codes)} codes × {len(pressures)} pressures")
    print(f"{'='*60}\n")

    all_results = []
    case_num = 0

    for ps in size_dicts:
        # Use mid-range WT for more interesting results
        wt_m = select_analysis_wt(ps, pipe_catalog)

        for code, code_name in zip(design_codes, display_names):
            for pi_mpa in pressures:
                case_num += 1
                pi_pa = pi_mpa * 1e6

                print(f"  Case {case_num:3d}/{total_cases} | {ps['name']:>4s} X65 WT={wt_m*1000:.1f}mm | {code_name:<14s} | {pi_mpa} MPa...",
                      end="")

                try:
                    result = run_single_analysis(ps["od_m"], wt_m, pi_pa, pe, code, config=config)
                    if result:
                        record = {
                            "pipe_size": ps["name"],
                            "od_mm": ps["od_mm"],
                            "od_m": ps["od_m"],
                            "wt_mm": round(wt_m * 1000, 2),
                            "wt_m": wt_m,
                            "grade": grade,
                            "code": code_name,
                            "internal_pressure_mpa": pi_mpa,
                            "external_pressure_mpa": round(pe / 1e6, 3),
                            "water_depth_m": water_depth,
                            "is_safe": result["is_safe"],
                            "governing_check": result["governing_check"],
                            "max_utilisation": round(result["max_utilisation"], 4),
                            "checks": {k: round(v, 4) for k, v in result["checks"].items()},
                        }
                        all_results.append(record)
                        status = "PASS" if result["is_safe"] else "FAIL"
                        print(f" util={result['max_utilisation']:.3f} [{status}]")
                    else:
                        # Normalized failure record — SAME 14 FROZEN keys, nulls for N/A (BD-1).
                        all_results.append(
                            _normalize_failure_record(ps, code_name, pi_mpa, pe, config=config)
                        )
                        print(" [N/A]")
                except Exception as exc:
                    print(f" [ERROR: {exc}]")
                    all_results.append(
                        _normalize_failure_record(ps, code_name, pi_mpa, pe, governing=str(exc), config=config)
                    )

    # BD-1 drift guard: every case must carry exactly the 14 FROZEN keys before serialization.
    for rec in all_results:
        if set(rec.keys()) != set(FROZEN_RESULT_KEYS):
            raise AssertionError(
                "result record key set drift (BD-1): "
                f"{sorted(rec.keys())} != {sorted(FROZEN_RESULT_KEYS)}"
            )

    df = pd.DataFrame(all_results)
    print(f"\n  ✓ Sweep complete: {len(all_results)} results collected")
    return all_results, df


# ---------------------------------------------------------------------------
# Summary table
# ---------------------------------------------------------------------------

def build_summary_table(
    cached_summary: Optional[List[Dict]] = None,
    config: Optional[Any] = None,
) -> pd.DataFrame:
    """Build summary: pipe size x code -> min WT, governing check.

    When *cached_summary* is provided (list of row dicts from JSON), rebuild
    the DataFrame directly without running engineering calculations.
    When *config* is supplied its sizes/codes/design pressure drive the table.
    """
    if cached_summary is not None:
        return pd.DataFrame(cached_summary)

    pe = external_pressure_pa(config=config)
    pi = config.design_pressure_pa if config is not None else 20e6
    sizes = config_pipe_sizes(config)
    codes = config.design_codes if config is not None else CODES
    code_display = (
        dict(zip(config.design_codes, config.codes)) if config is not None else CODE_NAMES
    )

    rows = []
    for ps in sizes:
        for code in codes:
            min_wt, gov = find_min_wall_thickness(ps["od_m"], pi, pe, code, config=config)
            rows.append({
                "Pipe Size": ps["name"],
                "OD (mm)": ps["od_mm"],
                "Code": code_display[code],
                "Min WT (mm)": round(min_wt * 1000, 2),
                "Governing Check": (gov or "N/A").replace("_", " ").title(),
                "Status": "PASS" if min_wt < ps["od_m"] / 2 * 0.9 else "MARGINAL",
            })

    return pd.DataFrame(rows)


# ---------------------------------------------------------------------------
# Build HTML report
# ---------------------------------------------------------------------------

def _flat_propagation_sweep(cases: List[Dict]) -> bool:
    """Compare pressures within one pipe size and design code."""
    utilisation = cases[0]["max_utilisation"]
    return (
        isinstance(utilisation, (int, float))
        and math.isfinite(utilisation)
        and len({r["internal_pressure_mpa"] for r in cases}) > 1
        and all(
            r["governing_check"] in ("propagation_buckling", "propagation")
            and r["max_utilisation"] == utilisation
            for r in cases
        )
    )


def _pressure_sweep_notes(results: List[Dict], depth: str, design_pressure: str) -> str:
    """Explain Chart 3 only where the sweep supports a conclusion for that size."""
    def join_labels(labels: List[str]) -> str:
        if len(labels) == 1:
            return labels[0]
        return ", ".join(labels[:-1]) + " and " + labels[-1]

    by_size = defaultdict(list)
    for row in results:
        by_size[row["pipe_size"]].append(row)

    flat_sizes = []
    undersized = []
    individual_failures = []
    for size, cases in by_size.items():
        label = escape(size, quote=False)
        by_code = defaultdict(list)
        for row in cases:
            by_code[row["code"]].append(row)
        if all(_flat_propagation_sweep(group) for group in by_code.values()):
            flat_sizes.append(label)

        # A missing analysis has is_safe=None and cannot establish a failure.
        if all(row["is_safe"] is False for row in cases):
            undersized.append(label)
        else:
            for code, group in by_code.items():
                failed = [
                    escape(str(r["internal_pressure_mpa"])) for r in group if r["is_safe"] is False
                ]
                if failed:
                    individual_failures.append(
                        f"{label} under {escape(code)} at {join_labels(failed)} MPa"
                    )

    notes = []
    if undersized:
        notes.append(
            f"At {depth} m, the selected wall is undersized in every case "
            f"for {join_labels(undersized)} pipe."
        )
    if individual_failures:
        notes.append(f"The selected wall fails for {join_labels(individual_failures)}.")
    if notes:
        notes[-1] += (
            ' See <a href="#chart-min_wt_vs_pipe_size">Chart 2</a> for the minimum '
            f"wall thickness at {design_pressure} MPa internal pressure."
        )
    if flat_sizes:
        notes.append(
            f"Propagation buckling governs at every tested pressure for {join_labels(flat_sizes)} pipe. "
            "For each size and code, utilisation stays constant because external pressure "
            "and the diameter-to-wall-thickness ratio (D/t) stay fixed."
        )
    return "".join(f"<p>{note}</p>" for note in notes)


def _add_screening_sheet(report, results, smys, smts, corrosion, safety_class):
    """Compare codes at the same wall, depth and pressure as the peak case."""
    from digitalmodel.common.calculation_sheet import Decision, UNKNOWN, numeric

    evaluated = [r for r in results if numeric(r["max_utilisation"])]
    if not evaluated:
        report.add_calculation_sheet(Decision(), [], "No evaluated wall checks.")
        return
    failures = [r for r in evaluated if r["is_safe"] is False]
    peak = max(failures or evaluated, key=lambda r: r["max_utilisation"])
    verdict = UNKNOWN
    if failures:
        verdict = "FAIL"
    elif len(evaluated) == len(results) and all(r["is_safe"] is True for r in results):
        verdict = "PASS"

    keys = ("od_m", "wt_m", "grade", "internal_pressure_mpa", "external_pressure_mpa",
            "water_depth_m")
    ratios = {r["code"]: r["max_utilisation"] for r in results
              if all(r[key] == peak[key] for key in keys)}
    check = (peak["governing_check"] or UNKNOWN).replace("_", " ")
    decision = Decision(verdict, peak["max_utilisation"], f'{peak["code"]} · {check}', ratios)
    inputs = [
        {"name": name, "value": value, "unit": unit, "source": source}
        for name, value, unit, source in (
            ("Outside diameter", peak["od_mm"], "mm", "Pipe size table"),
            ("Wall thickness", peak["wt_mm"], "mm", "Selected catalogue wall"),
            ("Steel grade", peak["grade"], "-", "Sweep settings"),
            ("Water depth", peak["water_depth_m"], "m", "Sweep settings"),
            ("Internal pressure", peak["internal_pressure_mpa"], "MPa", "Pressure sweep"),
            ("External pressure", peak["external_pressure_mpa"], "MPa", "Hydrostatic head"),
            ("SMYS", smys, "MPa", "Sweep settings"),
            ("SMTS", smts, "MPa", "Sweep settings"),
            ("Corrosion allowance", corrosion, "mm", "Sweep settings"),
            ("Safety class", safety_class, "-", "Sweep settings"),
        )
    ]
    report.add_calculation_sheet(
        decision, inputs, "Internal screening · Highest reported utilisation for the selected "
        f"catalogue walls ({len(evaluated)} of {len(results)} cases evaluated).",
    )


def build_report(
    fig1: go.Figure,
    fig2: go.Figure,
    fig3: go.Figure,
    fig4: go.Figure,
    fig5: go.Figure,
    summary_df: pd.DataFrame,
    all_results: List[Dict],
    penalty_info: Dict,
    total_cases: int,
    output_path: Optional[Path] = None,
    config: Optional[Any] = None,
) -> str:
    """Build the branded HTML report.

    ``output_path`` defaults (inside the body) to the legacy Baseline location so the
    Baseline call stays byte-identical; a named Run passes a per-run path (per-run report).

    ``config`` (a ``ResolvedDemo02Config``) drives the report NARRATIVE so a client edit is
    reflected in the prose. When ``config is None`` the current Baseline literals are used
    as the fallback, keeping the Baseline call byte-identical.
    """
    print("\n[Report] Building HTML report...")

    # Narrative values: config-driven when a config is supplied, else today's Baseline
    # literals (so the `config is None` path renders byte-identical to the legacy report).
    if config is not None:
        n_sizes = len(config.sizes)
        n_codes = len(config.codes)
        n_pressures = len(config.internal_pressures_mpa)
        rpt_grade = config.grade
        rpt_smys_mpa = config.smys_pa / 1e6
        rpt_smts_mpa = config.smts_pa / 1e6
        rpt_water_depth = config.water_depth_m
        rpt_pressures_list = ", ".join(str(p) for p in config.internal_pressures_mpa)
        rpt_corrosion_mm = config.corrosion_allowance_m * 1000
        rpt_design_pressure = config.design_pressure_mpa
    else:
        n_sizes, n_codes, n_pressures = 6, 3, 4
        rpt_grade = "X65"
        rpt_smys_mpa = 448.0
        rpt_smts_mpa = 531.0
        rpt_water_depth = 500.0
        rpt_pressures_list = "10, 15, 20, 25"
        rpt_corrosion_mm = 1.0
        rpt_design_pressure = 20

    # Render scalars with the legacy literal formatting so the Baseline path is byte-identical:
    # water depth as "500m" (no decimal), SMYS/SMTS/corrosion as integers when whole.
    def _fmt_num(value: float) -> str:
        return str(int(value)) if float(value).is_integer() else str(value)

    water_depth_str = _fmt_num(rpt_water_depth)
    # Calculated, not fixed text: 1025 x 9.80665 x 500 m = 5.026 MPa (#5415, PRO-121).
    p_ext_str = f"{external_pressure_pa(depth=rpt_water_depth, config=config) / 1e6:.3f}"
    smys_str = _fmt_num(rpt_smys_mpa)
    smts_str = _fmt_num(rpt_smts_mpa)
    corrosion_str = _fmt_num(rpt_corrosion_mm)
    design_pressure_str = _fmt_num(rpt_design_pressure)

    report = GTMReportBuilder(
        title="Pipeline Wall Thickness — Multi-Code Comparison",
        subtitle=f"{total_cases} parametric cases across {n_sizes} pipe sizes, {n_codes} design codes, and {n_pressures} operating pressures",
        demo_id="demo_02",
        case_count=total_cases,
        code_refs=[
            "DNV-ST-F101 (2021) — Submarine Pipeline Systems",
            "API RP 1111 (2015) — Offshore Hydrocarbon Pipelines (Limit State Design)",
            "PD 8010-2 (2015) — Code of Practice for Pipelines – Part 2: Subsea Pipelines",
            "API 5L (2018) — Line Pipe (material grades)",
        ],
    )

    _add_screening_sheet(
        report, all_results, rpt_smys_mpa, rpt_smts_mpa, rpt_corrosion_mm,
        config.safety_class_label if config is not None else "MEDIUM",
    )

    # Methodology section
    methodology_html = """
    <p>This analysis compares minimum wall thickness requirements across three widely-used
    subsea pipeline design codes. Each code uses a different philosophy:</p>
    
    <h3>DNV-ST-F101 (2021)</h3>
    <p>Uses <strong>Load and Resistance Factor Design (LRFD)</strong> with partial safety factors
    on both loads and resistance. The most granular approach with separate factors for safety class
    (Low/Medium/High), material resistance (γ<sub>m</sub>=1.15), and condition
    (γ<sub>SC</sub> varies by safety class). Performs four limit state checks: pressure containment,
    collapse, propagation buckling, and combined loading.</p>
    
    <h3>API RP 1111 (2015)</h3>
    <p>Uses <strong>Working Stress Design (WSD)</strong> with single design factors applied to
    material strength. The burst check uses a Barlow-based approach with f<sub>d</sub>=0.72.
    Collapse uses an elastic-plastic transition formula. Generally the least conservative
    of the three codes for typical offshore conditions.</p>
    
    <h3>PD 8010-2 (2015)</h3>
    <p>Also uses <strong>Working Stress Design (WSD)</strong> based on British Standards tradition.
    Similar design factor approach (f<sub>d</sub>=0.72 for hoop stress) with an additional
    Von Mises equivalent stress check (σ<sub>e</sub> ≤ 0.9 × SMYS). Includes collapse and
    propagation checks similar to API.</p>
    
    <h3>Common Parameters</h3>
    <ul>
        <li>Grade: API 5L {rpt_grade} (SMYS = {smys_str} MPa, SMTS = {smts_str} MPa)</li>
        <li>Water depth: {water_depth_str} m (external pressure {p_ext_str} MPa)</li>
        <li>Internal pressures: {rpt_pressures_list} MPa</li>
        <li>Corrosion allowance: {corrosion_str} mm</li>
        <li>Safety Class: Medium (DNV), standard factors (API, PD 8010-2)</li>
    </ul>
    """.format(
        rpt_grade=rpt_grade,
        smys_str=smys_str,
        smts_str=smts_str,
        water_depth_str=water_depth_str,
        p_ext_str=p_ext_str,
        rpt_pressures_list=rpt_pressures_list,
        corrosion_str=corrosion_str,
    )
    report.add_methodology(methodology_html)

    # Charts
    report.add_chart(
        "lifecycle_utilisation",
        fig1,
        title="Chart 1: Lifecycle Utilisation by Design Code",
        subtitle="Max utilisation across limit states for each lifecycle phase. Use dropdown to select pipe size.",
    )

    report.add_chart(
        "min_wt_vs_pipe_size",
        fig2,
        title="Chart 2: Minimum Required Wall Thickness vs Pipe Size",
        subtitle=f"At {design_pressure_str} MPa internal pressure, {water_depth_str}m water depth, {rpt_grade} grade. Shaded band shows code penalty.",
    )

    report.add_chart(
        "utilisation_heatmap",
        fig3,
        title="Chart 3: Utilisation Heatmap — Pipe Size × Internal Pressure",
        subtitle=(
            "Each column uses a fixed catalogue wall thickness. Hover over a cell "
            "to see the thickness and governing check."
            + _pressure_sweep_notes(all_results, water_depth_str, design_pressure_str)
        ),
    )

    report.add_chart(
        "weight_penalty",
        fig4,
        title="Chart 4: Steel Weight Penalty — Code Conservatism Cost",
        subtitle=f"Difference in required WT between most and least conservative code, at {design_pressure_str} MPa.",
    )

    report.add_chart(
        "governing_limit_state",
        fig5,
        title="Chart 5: Governing Limit State Distribution",
        subtitle="Which limit state governs across all parametric cases, broken down by code.",
    )

    # Summary table
    report.add_table(
        "Summary: Minimum Wall Thickness by Pipe Size and Code",
        summary_df,
        subtitle=f"At {design_pressure_str} MPa internal pressure, {water_depth_str}m water depth, {rpt_grade} grade, Safety Class Medium",
        status_col="Status",
    )

    # Live mode teaser
    report.add_live_mode_teaser(
        analysis_type="wall thickness verification"
    )

    # Assumptions
    report.add_assumptions([
        f"All analyses use API 5L {rpt_grade} grade (SMYS = {smys_str} MPa, SMTS = {smts_str} MPa)",
        f"Water depth fixed at {water_depth_str} m for all cases (P_ext = {p_ext_str} MPa)",
        "Corrosion allowance = 1.0 mm internal, 0.0 mm external (intact coating assumed)",
        "Fabrication tolerance = 12.5% (DNV default for seamless pipe)",
        "Ovality = 0.5% (Dmax-Dmin)/Dnom — conservative for good-quality pipe",
        "Seamless pipe fabrication (α_fab = 1.0 for DNV, no UOE derating)",
        "Temperature derating not applied (operating temperature < 50°C assumed)",
        "Safety Class Medium used for DNV (typical for production pipelines)",
        "Lifecycle phases use simplified bending moments and tensions",
        "No dynamic loading or fatigue effects considered",
        "Wall thicknesses from standard pipe schedules per ASME B36.10M",
    ])

    # Build and save
    if output_path is None:
        output_path = OUTPUT_DIR / "demo_02_wall_thickness_report.html"
    output_path = Path(output_path)
    output_path.parent.mkdir(parents=True, exist_ok=True)
    html = report.build(output_path)

    print(f"  ✓ Report saved to: {output_path}")
    return html


# ---------------------------------------------------------------------------
# Results Store subcommands: `lookup` + `rebuild-db`
#
# These are dispatched by an argv-sniff in __main__ so they NEVER touch the existing sweep
# parser — the no-arg / --from-cache / --force / --results-dir / --run-id sweep path stays
# byte-identical. Each subcommand builds its OWN ArgumentParser over sys.argv[2:].
# ---------------------------------------------------------------------------

# Columns shown by `lookup`, in a clean operator-facing order.
_LOOKUP_DISPLAY_COLS = [
    "pipe_size",
    "code",
    "internal_pressure_mpa",
    "wt_mm",
    "is_safe",
    "governing_check",
    "max_utilisation",
    "check_pressure_containment",
    "check_collapse",
    "check_propagation_buckling",
    "check_combined_loading",
]


def lookup_main(argv: List[str]) -> int:
    """`lookup` subcommand: read-only filtered SELECT over the demo_02 Results Store cache.

    Returns a process exit code (0 = ok, non-zero = error such as a missing db).
    """
    import sqlite3

    try:
        import results_store_demo02 as rs
    except ImportError:  # pragma: no cover — packaged import path fallback.
        from examples.demos.gtm import results_store_demo02 as rs

    parser = argparse.ArgumentParser(
        prog="demo_02_wall_thickness_multicode.py lookup",
        description="Look up cases in the demo_02 Results Store (read-only SQLite cache).",
    )
    parser.add_argument("--run-id", type=str, default=BASELINE_RUN_ID,
                        help=f"Run to query (default '{BASELINE_RUN_ID}').")
    parser.add_argument("--pipe-size", type=str, default=None,
                        help='Pipe size filter, INCLUDING the literal \'"\' (e.g. \'12"\').')
    parser.add_argument("--code", type=str, default=None,
                        help='Design code filter — the SPACED display string '
                             f'(one of: {", ".join(CODE_NAME_STRINGS)}).')
    parser.add_argument("--pressure", type=int, default=None,
                        help="Internal pressure filter in MPa (e.g. 20).")
    group = parser.add_mutually_exclusive_group()
    group.add_argument("--safe", action="store_true",
                       help="Only cases that PASSED (is_safe = 'True').")
    group.add_argument("--unsafe", action="store_true",
                       help="Only cases that FAILED (is_safe = 'False').")
    parser.add_argument("--base-dir", type=Path, default=RESULTS_DIR,
                        help="Store base dir (default the demo's results/ dir).")
    args = parser.parse_args(argv)

    # Validate run_id before using it (clean error + non-zero exit, no traceback).
    try:
        validate_run_id(args.run_id)
    except ValueError as exc:
        print(f"[ERROR] {exc}")
        return 2

    # M-2: validate --code against the 3 known display strings.
    if args.code is not None and args.code not in CODE_NAME_STRINGS:
        print(f"unknown code; valid: {CODE_NAME_STRINGS}")
        return 2

    db_path = rs._db_path(args.base_dir)
    if not db_path.exists():
        # Do NOT create the db; clear, actionable message; non-zero exit.
        print(
            f"No results.db at {db_path} — run a sweep first "
            f"(e.g. `... --run-id {BASELINE_RUN_ID}`) or `... rebuild-db`."
        )
        return 1

    # Open strictly read-only via a file: URI so a query never mutates/creates the cache.
    conn = sqlite3.connect(f"file:{db_path}?mode=ro", uri=True)
    try:
        # Distinct message for an unknown run_id vs. a zero-row filter result.
        known_runs = [r[0] for r in conn.execute("SELECT run_id FROM runs ORDER BY run_id")]
        if args.run_id not in known_runs:
            available = ", ".join(known_runs) if known_runs else "(none)"
            print(f"run_id '{args.run_id}' not found; available: {available}")
            return 1

        # Build a parameterized WHERE. Each filter binds the value verbatim (parameter
        # binding makes the literal '"' in pipe_size and the spaced code string safe).
        where = ["run_id = ?"]
        params: List[Any] = [args.run_id]
        if args.pipe_size is not None:
            where.append("pipe_size = ?")
            params.append(str(args.pipe_size))
        if args.code is not None:
            where.append("code = ?")
            params.append(str(args.code))
        if args.pressure is not None:
            where.append("internal_pressure_mpa = ?")
            params.append(int(args.pressure))
        if args.safe:
            # M-1: literal TEXT token, NOT bool/int.
            where.append("is_safe = ?")
            params.append("True")
        elif args.unsafe:
            where.append("is_safe = ?")
            params.append("False")

        cols = ", ".join(_LOOKUP_DISPLAY_COLS)
        sql = (
            f"SELECT {cols} FROM cases WHERE {' AND '.join(where)} "
            "ORDER BY pipe_size, code, internal_pressure_mpa"
        )
        rows = conn.execute(sql, params).fetchall()
    finally:
        conn.close()

    if not rows:
        print("0 cases match.")
        return 0

    # Clean fixed-width table.
    widths = [len(c) for c in _LOOKUP_DISPLAY_COLS]
    str_rows = [[("" if v is None else str(v)) for v in row] for row in rows]
    for r in str_rows:
        for i, cell in enumerate(r):
            widths[i] = max(widths[i], len(cell))
    header = "  ".join(c.ljust(widths[i]) for i, c in enumerate(_LOOKUP_DISPLAY_COLS))
    print(header)
    print("  ".join("-" * widths[i] for i in range(len(_LOOKUP_DISPLAY_COLS))))
    for r in str_rows:
        print("  ".join(cell.ljust(widths[i]) for i, cell in enumerate(r)))
    print(f"\n{len(rows)} case(s) matched.")
    return 0


def rebuild_main(argv: List[str]) -> int:
    """`rebuild-db` subcommand: regenerate the SQLite cache + index.csv from the text source."""
    import sqlite3

    try:
        import results_store_demo02 as rs
    except ImportError:  # pragma: no cover — packaged import path fallback.
        from examples.demos.gtm import results_store_demo02 as rs

    parser = argparse.ArgumentParser(
        prog="demo_02_wall_thickness_multicode.py rebuild-db",
        description="Rebuild the demo_02 Results Store SQLite cache + index.csv from "
                    "the per-run cases.csv / manifest.json text source of truth.",
    )
    parser.add_argument("--base-dir", type=Path, default=RESULTS_DIR,
                        help="Store base dir (default the demo's results/ dir).")
    args = parser.parse_args(argv)

    db_path = rs.rebuild_db(args.base_dir)
    print(f"Results Store rebuilt: {db_path}")
    conn = sqlite3.connect(f"file:{db_path}?mode=ro", uri=True)
    try:
        n_runs = conn.execute("SELECT COUNT(*) FROM runs").fetchone()[0]
        n_cases = conn.execute("SELECT COUNT(*) FROM cases").fetchone()[0]
        per_run = conn.execute(
            "SELECT run_id, COUNT(*) FROM cases GROUP BY run_id ORDER BY run_id"
        ).fetchall()
    finally:
        conn.close()
    print(f"  runs: {n_runs}   cases: {n_cases}")
    for run_id, n in per_run:
        print(f"    {run_id}: {n} cases")
    return 0


# ---------------------------------------------------------------------------
# Main
# ---------------------------------------------------------------------------

def main():
    """Run the full demo pipeline."""
    parser = argparse.ArgumentParser(
        description="GTM Demo 2: Pipeline Wall Thickness — Multi-Code Comparison",
    )
    parser.add_argument(
        "--from-cache",
        action="store_true",
        help="Load results from cached JSON instead of re-running the sweep",
    )
    parser.add_argument(
        "--force",
        action="store_true",
        help="Force re-run even if cached results exist",
    )
    parser.add_argument(
        "--results-dir",
        default=None,
        help="Override the results directory (legacy JSON + Results Store). "
        "Defaults to the demo's results/ dir.",
    )
    parser.add_argument(
        "--run-id",
        type=str,
        default=BASELINE_RUN_ID,
        help="Run identifier for the Results Store + per-run report dir "
        f"(default '{BASELINE_RUN_ID}', the Baseline Run). A named run writes its report "
        "to output/parametric/demo_02/<run_id>/report.html and seeds <run_id> in the Store.",
    )
    parser.add_argument(
        "--config",
        type=Path,
        default=BASELINE_CONFIG_PATH,
        help="Path to the Sweep Config yaml driving the run (axes, constants, catalogs, "
        f"artifact paths). Defaults to the committed baseline ({BASELINE_CONFIG_PATH.name}); "
        "point it at your own yaml to run a client config without editing the baseline.",
    )
    args = parser.parse_args()

    # Validate the config path up front (clear error, never a raw traceback later). Both the
    # path resolver and the full loader read this same file.
    config_path = Path(args.config)
    if not config_path.exists():
        print(f"[ERROR] --config path does not exist: {config_path}")
        sys.exit(2)

    # Validate run_id BEFORE any run dir / report path is built from it (path-traversal /
    # empty / collision guard). Clean error + non-zero exit, never a raw traceback.
    try:
        validate_run_id(args.run_id)
    except ValueError as exc:
        print(f"[ERROR] {exc}")
        sys.exit(2)

    # --from-cache regenerates the Baseline report only (cached data is always the baseline
    # 72 cases). A named --run-id under --from-cache would write a mislabeled report, so warn
    # AND force the report path back to the legacy Baseline location below.
    if args.from_cache and args.run_id != BASELINE_RUN_ID:
        warnings.warn(
            f"--from-cache regenerates the baseline report only; --run-id '{args.run_id}' "
            "will not produce a named Results Store row (run without --from-cache to compute "
            "a named run). The report is written to the baseline path.",
            stacklevel=2,
        )

    start_time = time.time()

    print("=" * 60)
    print("  GTM Demo 2: Pipeline Wall Thickness — Multi-Code Comparison")
    print("=" * 60)

    # Resolve catalog + artifact PATHS from the committed Baseline yaml (engineering-free,
    # so this also runs on the --from-cache path). On any load failure fall back to the
    # committed module dirs so the demo still runs. The CLI --results-dir always wins.
    pipelines_path = DATA_DIR / "pipelines.json"
    design_codes_path = DATA_DIR / "design_codes.json"
    yaml_results_root = RESULTS_DIR
    yaml_output_root = OUTPUT_DIR
    try:
        try:
            from sweep_config_demo02 import load_demo02_paths
        except ImportError:  # pragma: no cover — packaged import path fallback.
            from examples.demos.gtm.sweep_config_demo02 import load_demo02_paths
        paths = load_demo02_paths(config_path)
        pipelines_path = paths.pipelines_path
        design_codes_path = paths.design_codes_path
        yaml_results_root = paths.results_root
        yaml_output_root = paths.output_root
    except Exception as exc:  # noqa: BLE001 — committed-baseline fallback is intentional.
        logger.warning(
            "Could not resolve paths from %s (%s); using committed defaults.",
            config_path, exc,
        )

    results_dir = Path(args.results_dir) if args.results_dir else yaml_results_root
    results_path = results_dir / "demo_02_wall_thickness_results.json"

    # 1. Load data files
    print("\n[1/7] Loading input data...")
    with open(pipelines_path, "r") as f:
        pipe_data = json.load(f)
    pipe_catalog = pipe_data["pipes"]
    print(f"  ✓ Loaded {len(pipe_catalog)} pipe sizes from pipelines.json")

    with open(design_codes_path, "r") as f:
        code_data = json.load(f)
    print(f"  ✓ Loaded {len(code_data['codes'])} design codes from design_codes.json")

    # ── Step 2: Run sweep or load cache ────────────────────────────────────
    # config is the resolved Sweep Config; it is loaded only on the recompute path. In the
    # --from-cache path it stays None and the chart builders read the cached intermediate
    # data (never recompute), so the legacy-global fallback inside them is never exercised.
    config = None
    use_cache = args.from_cache and results_path.exists() and not args.force
    if use_cache:
        print("\n[2/7] Loading cached results...")
        with open(results_path, "r") as f:
            cached = json.load(f)

        all_results = cached.get("results", [])
        results_df = pd.DataFrame(all_results)
        total_cases = len(all_results)
        cached_lifecycle = cached.get("lifecycle_phases")
        cached_min_wt = cached.get("min_wall_thickness")
        cached_weight_penalty = cached.get("weight_penalty")
        cached_summary = cached.get("summary")
        print(f"  Loaded {total_cases} cached results from {results_path.name}")

        if not _cache_has_intermediate_data(cached):
            print(
                "  ! Cache missing intermediate chart data; falling back to full recalculation "
                "to refresh legacy results"
            )
            use_cache = False

    if not use_cache:
        # Load engineering modules and run full calculations
        _load_engineering_modules()
        _init_code_constants()

        # Load the committed Baseline Sweep Config LAZILY here (recompute path only) so
        # --from-cache works without it. The loader reuses the just-built CODE_NAMES inverse
        # map + SafetyClass enum to avoid a second engineering import.
        try:
            from sweep_config_demo02 import load_demo02_config
        except ImportError:  # pragma: no cover — packaged import path fallback.
            from examples.demos.gtm.sweep_config_demo02 import load_demo02_config
        code_name_map = {display: code for code, display in CODE_NAMES.items()}
        config = load_demo02_config(
            config_path,
            code_name_map=code_name_map,
            safety_class_enum=SafetyClass,
        )
        # All config now lives in the yaml and is wired through the analysis, charts, summary,
        # and report (ADR-0005): editing a constant changes results live, so the Phase-1
        # loud-refuse guard is gone.

        print("\n[2/7] Running parametric sweep...")
        all_results, results_df = run_parametric_sweep(pipe_catalog, config=config)
        total_cases = len(all_results)
        cached_lifecycle = None
        cached_min_wt = None
        cached_weight_penalty = None
        cached_summary = None

        # Results Store (additive): persist the run alongside the legacy JSON/HTML.
        # RECOMPUTE branch only (config is not None). D-1: if --from-cache demoted to
        # recompute (stale cache), force the BASELINE run_id so we never seed a named row
        # the --from-cache warning said wouldn't exist.
        _store_write_run(
            run_id=(BASELINE_RUN_ID if args.from_cache else args.run_id),
            config=config,
            results=all_results,
            base_dir=results_dir,
        )
    elif not CODES:
        # Fast regen uses string-coded cache data, but downstream chart builders still
        # expect the code-name constants to be initialised.
        _load_engineering_modules()
        _init_code_constants()

    # 3. Build charts
    print("\n[3/7] Building charts...")
    fig1, lifecycle_data = build_chart_1_lifecycle(
        pipe_catalog=pipe_catalog,
        cached_lifecycle=cached_lifecycle,
        config=config,
    )
    fig2, min_wt_data = build_chart_2_min_wt(
        cached_min_wt=cached_min_wt,
        config=config,
    )
    fig3 = build_chart_3_heatmap(
        pipe_catalog=pipe_catalog,
        cached_results=all_results if (args.from_cache and not args.force) else None,
        config=config,
    )
    fig4, penalty_info, weight_penalty_data = build_chart_4_weight_penalty(
        cached_weight_penalty=cached_weight_penalty,
        cached_min_wt=cached_min_wt,
        config=config,
    )
    fig5 = build_chart_5_sunburst(all_results)

    # 4. Build summary table
    print("\n[4/7] Building summary table...")
    summary_df = build_summary_table(cached_summary=cached_summary, config=config)
    print(summary_df.to_string(index=False))

    # 5. Build HTML report
    print("\n[5/7] Building HTML report...")
    # Baseline Run keeps the legacy output path (byte-identical); a named Run writes a per-run
    # report under output/parametric/demo_02/<run_id>/report.html. Under --from-cache the data
    # is always the baseline 72, so a named run is forced back to the baseline path (N-6).
    if args.run_id == BASELINE_RUN_ID or args.from_cache:
        report_path: Optional[Path] = None  # build_report defaults to the legacy Baseline path
    else:
        report_path = yaml_output_root / "parametric" / DEMO_ID / args.run_id / "report.html"
    build_report(fig1, fig2, fig3, fig4, fig5, summary_df, all_results, penalty_info,
                 total_cases, output_path=report_path, config=config)
    if report_path is not None:
        print(f"  Per-run report written to: {report_path}")

    # 6. Save JSON results
    if not args.from_cache or args.force:
        print("\n[6/7] Saving JSON results...")
        results_dir.mkdir(parents=True, exist_ok=True)

        # D3: metadata must report the axes ACTUALLY swept, not the module constants. Derive
        # them from the produced results in first-seen order, so a subset config reports the
        # subset (for the baseline run these equal PIPE_SIZES / CODE_NAME_STRINGS).
        def _distinct_first_seen(records: List[Dict[str, Any]], key: str) -> list:
            seen: Dict[Any, None] = {}
            for rec in records:
                value = rec.get(key)
                if value not in seen:
                    seen[value] = None
            return list(seen)

        swept_pipe_sizes = _distinct_first_seen(all_results, "pipe_size")
        swept_codes = _distinct_first_seen(all_results, "code")

        # Metadata scalars come from the resolved config on the recompute path; fall back to
        # the module constants only when config is unavailable (e.g. --from-cache --force with
        # a stale cache that never loaded a config). For the baseline run these are equal.
        meta_pressures = (
            config.internal_pressures_mpa if config is not None else INTERNAL_PRESSURES_MPA
        )
        meta_water_depth = config.water_depth_m if config is not None else WATER_DEPTH
        meta_grade = config.grade if config is not None else GRADE
        meta_smys = config.smys_pa if config is not None else SMYS
        meta_smts = config.smts_pa if config is not None else SMTS
        meta_corrosion = (
            config.corrosion_allowance_m if config is not None else CORROSION_ALLOWANCE
        )

        json_output = {
            "metadata": {
                "demo": "GTM Demo 2: Wall Thickness Multi-Code Comparison",
                "total_cases": total_cases,
                "pipe_sizes": swept_pipe_sizes,
                "codes": swept_codes,
                "internal_pressures_mpa": meta_pressures,
                "water_depth_m": meta_water_depth,
                "grade": meta_grade,
                "smys_mpa": meta_smys / 1e6,
                "smts_mpa": meta_smts / 1e6,
                "corrosion_allowance_mm": meta_corrosion * 1000,
            },
            "summary": summary_df.to_dict(orient="records"),
            "results": all_results,
            "lifecycle_phases": lifecycle_data,
            "min_wall_thickness": min_wt_data,
            "weight_penalty": weight_penalty_data,
        }

        with open(results_path, "w") as f:
            json.dump(json_output, f, indent=2, default=str)
        print(f"  ✓ Results saved to: {results_path}")
    else:
        print("\n[6/7] Skipping JSON save (loaded from cache)")

    # 7. Done
    elapsed = time.time() - start_time
    print(f"\n[7/7] Complete!")
    print(f"{'='*60}")
    print(f"  Total cases analysed:  {total_cases}")
    print(f"  HTML report:           output/demo_02_wall_thickness_report.html")
    print(f"  JSON results:          {results_path}")
    print(f"  Time elapsed:          {elapsed:.1f} seconds")
    print(f"{'='*60}")


if __name__ == "__main__":
    # Argv-sniff dispatch: the `lookup` / `rebuild-db` subcommands are handled by their OWN
    # parsers over sys.argv[2:] and NEVER reach the sweep parser, so the no-arg / --from-cache
    # / --force / --results-dir / --run-id sweep path is untouched and byte-identical.
    if len(sys.argv) > 1 and sys.argv[1] == "lookup":
        sys.exit(lookup_main(sys.argv[2:]))
    elif len(sys.argv) > 1 and sys.argv[1] == "rebuild-db":
        sys.exit(rebuild_main(sys.argv[2:]))
    else:
        main()
